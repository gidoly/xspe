;;;; src/isel/pru.lisp - TI PRU as an isel host: automatic tiles from DEFPRU semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Single-ISA host layer (docs/isa.md, "As a host"), built with the generic
;;;; DEFINSN host builder (src/isel/host.lisp: INSN-HOST, INSN-TILE, WIDTH-NORMAL):
;;;;
;;;;  - R0..R31 are 32-bit GPRs (:reg n) with no hard-wired zero register.
;;;;  - Pure full-32-bit GPR ALU/shift/min/max/bit/immediate/load instructions
;;;;    and 32-bit memory stores are extracted directly from DEFPRU semantics
;;;;    via GUEST-WRITES, filtering out carry flag writes (mirroring ceva.lisp).
;;;;  - Costs come from ISA.PRU:PRU-INSN-COST-UNITS (core:cost + fetch width).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(pru-insn-result pru-tiles pru-host pru-guest-result pru-pru-tilings verify-pru))

  (defun pru-carry-write-p (w)
    (let ((key (car w)))
      (and (consp key)
           (eq (car key) :place)
           (consp (second key))
           (or (eq (car (second key)) 'isa.pru:pru-carry)
               (and (eq (car (second key)) :slot)
                    (string-equal (symbol-name (second (second key))) "CARRY"))))))

  (defun pru-insn-result (insn)
    "-> the key of INSN's single non-carry pure write ((:reg f) or (:effect mem-write)),
     its value expression, and trap conditions; nil when it reads carry or other
     control state or performs multi-destination/burst writes."
    (multiple-value-bind (w traps) (guest-writes insn (guest-assumptions insn) :traps t)
      (when (and (listp w) (every #'consp w))
        (let* ((w (remove-if #'pru-carry-write-p (latest-writes w)))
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

  (defvar *pru-tiles* nil
    "Cached auto-extracted TI PRU host tiles.")

  (defun pru-tiles ()
    "Auto-extracted host tiles of ISA.PRU::PRU from DEFPRU semantics."
    (or *pru-tiles*
        (setq *pru-tiles*
              (loop for i in (isa-insn-list 'isa.pru::pru)
                    for tl = (insn-tile i #'pru-insn-result)
                    when tl collect tl))))

  (defun pru-host ()
    "Host table (tile.lisp) for TI PRU."
    (insn-host 'isa.pru::pru
               :tiles #'pru-tiles
               :cost (lambda (op kind) (declare (ignore kind)) (isa.pru:pru-insn-cost-units op))
               :bind-target (width-bind-target 32)))

  (defun pru-guest-result (insn)
    "The register field INSN writes (nil for a store), its value and traps in PRU host form."
    (multiple-value-bind (key e traps) (pru-insn-result insn)
      (when key
        (values (if (eq (car key) :reg) (second key) nil)
                (width-normal e insn)
                (mapcar (lambda (tr) (width-normal `(b2i ,tr) insn)) traps)))))

  (defun pru-pru-tilings ()
    "Identity tiling of every pure PRU instruction onto PRU host tiles."
    (insn-pair-tilings 'isa.pru::pru (pru-host) :result #'pru-guest-result :uwidth t))

  (defun verify-pru (name plan dest traps samples)
    "Verify PRU instruction NAME's tiled PLAN against PRU-EXECUTE on SAMPLES."
    (verify-insn-pair 'isa.pru::pru (pru-host) name plan dest traps samples))

  (define-isel-host :pru
    :tiles #'pru-tiles
    :leaf-p (getf (pru-host) :leaf-p)
    :cost (lambda (op kind) (declare (ignore kind)) (isa.pru:pru-insn-cost-units op))
    :operand (getf (pru-host) :operand))

  ;; Unary negation as 0 - x (covered directly by RSBI rd, rs1, 0)
  (defrewrite wrap-neg-is-zero-sub (w x)
    (wrap w (- x))
    (wrap w (- 0 x))))
