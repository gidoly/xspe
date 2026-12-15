;;;; src/isel/mep.lisp - Toshiba MeP as an isel host: automatic tiles from DEFMEP semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Single-ISA host layer (docs/isa.md, "As a host"), built with the generic
;;;; DEFINSN host builder (src/isel/host.lisp: INSN-HOST, INSN-TILE, WIDTH-NORMAL):
;;;;
;;;;  - R0..R15 are 32-bit GPRs (:reg n) with no hard-wired zero register.
;;;;  - Pure GPR ALU/shift/extend/immediate/load instructions and memory stores
;;;;    are extracted directly from DEFMEP semantics via GUEST-WRITES.
;;;;  - Costs come from ISA.MEP:MEP-INSN-COST-UNITS (core:cost + fetch width,
;;;;    preferring 16-bit instructions over 32-bit instructions on ties).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(mep-insn-result mep-tiles mep-host mep-guest-result mep-mep-tilings verify-mep))

  (defun mep-insn-result (insn)
    "-> the key of INSN's single pure write ((:reg f) or (:effect mem-write)),
     its value expression, and trap conditions; nil when it writes control
     registers/multiple destinations or reads other state."
    (multiple-value-bind (w traps) (guest-writes insn (guest-assumptions insn) :traps t)
      (when (and (listp w) (every #'consp w))
        (let* ((w (latest-writes w))
               (key (car (first w)))
               (e (cdr (first w))))
          (when (and (= (length w) 1)
                     (not (eq e :unknown))
                     (consp key)
                     (not (member :unknown traps))
                     (not (reads-other-state-p e))
                     (notany #'reads-other-state-p traps)
                     (or (and (eq (car key) :reg) (symbolp (second key)))
                         (and (eq (car key) :effect) (eq (second key) 'mem-write) (consp e))))
            (values key e traps))))))

  (defvar *mep-tiles* nil
    "Cached auto-extracted Toshiba MeP host tiles.")

  (defun mep-tiles ()
    "Auto-extracted host tiles of ISA.MEP::MEP from DEFMEP semantics."
    (or *mep-tiles*
        (setq *mep-tiles*
              (loop for i in (isa-insn-list 'isa.mep::mep)
                    for tl = (insn-tile i #'mep-insn-result)
                    when tl collect tl))))

  (defun mep-host ()
    "Host table (tile.lisp) for Toshiba MeP."
    (insn-host 'isa.mep::mep
               :tiles #'mep-tiles
               :cost (lambda (op kind) (declare (ignore kind)) (isa.mep:mep-insn-cost-units op))
               :bind-target (width-bind-target 32)))

  (defun mep-guest-result (insn)
    "The register field INSN writes (nil for a store), its value and traps in MeP host form."
    (multiple-value-bind (key e traps) (mep-insn-result insn)
      (when key
        (values (if (eq (car key) :reg) (second key) nil)
                (width-normal e insn)
                (mapcar (lambda (tr) (width-normal `(b2i ,tr) insn)) traps)))))

  (defun mep-mep-tilings ()
    "Identity tiling of every pure MeP instruction onto MeP host tiles."
    (insn-pair-tilings 'isa.mep::mep (mep-host) :result #'mep-guest-result :uwidth t))

  (defun verify-mep (name plan dest traps samples)
    "Verify MeP instruction NAME's tiled PLAN against MEP-EXECUTE on SAMPLES."
    (verify-insn-pair 'isa.mep::mep (mep-host) name plan dest traps samples))

  (define-isel-host :mep
    :tiles #'mep-tiles
    :leaf-p (getf (mep-host) :leaf-p)
    :cost (lambda (op kind) (declare (ignore kind)) (isa.mep:mep-insn-cost-units op))
    :operand (getf (mep-host) :operand)))
