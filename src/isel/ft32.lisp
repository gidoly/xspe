;;;; src/isel/ft32.lisp - FTDI FT32 as an isel host: automatic tiles from DEFFT32 semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Single-ISA host layer (docs/isa.md, "As a host"), built with the generic
;;;; DEFINSN host builder (src/isel/host.lisp: INSN-HOST, INSN-TILE, WIDTH-NORMAL):
;;;;
;;;;  - R0..R31 are 32-bit GPRs (:reg n) with no hard-wired zero register
;;;;    ($r29=$fp, $r30=$cc, $r31=$sp are architectural aliases).
;;;;  - Pure GPR ALU/shift/bitfield/mul/immediate/load instructions and memory stores
;;;;    are extracted directly from DEFFT32 semantics via GUEST-WRITES.
;;;;  - Costs come from ISA.FT32:FT32-INSN-COST-UNITS (core:cost + fetch width).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(ft32-insn-result ft32-tiles ft32-host ft32-guest-result ft32-ft32-tilings verify-ft32))

  (defun ft32-insn-result (insn)
    "-> the key of INSN's single pure write ((:reg f) or (:effect mem-write)),
     its value expression, and trap conditions; nil when it writes fixed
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

  (defvar *ft32-tiles* nil
    "Cached auto-extracted FTDI FT32 host tiles.")

  (defun ft32-tiles ()
    "Auto-extracted host tiles of ISA.FT32::FT32 from DEFFT32 semantics."
    (or *ft32-tiles*
        (setq *ft32-tiles*
              (loop for i in (isa-insn-list 'isa.ft32::ft32)
                    for tl = (insn-tile i #'ft32-insn-result)
                    when tl collect tl))))

  (defun ft32-host ()
    "Host table (tile.lisp) for FTDI FT32."
    (insn-host 'isa.ft32::ft32
               :tiles #'ft32-tiles
               :cost (lambda (op kind) (declare (ignore kind)) (isa.ft32:ft32-insn-cost-units op))
               :bind-target (width-bind-target 32)))

  (defun ft32-guest-result (insn)
    "The register field INSN writes (nil for a store), its value and traps in FT32 host form."
    (multiple-value-bind (key e traps) (ft32-insn-result insn)
      (when key
        (values (if (eq (car key) :reg) (second key) nil)
                (width-normal e insn)
                (mapcar (lambda (tr) (width-normal `(b2i ,tr) insn)) traps)))))

  (defun ft32-ft32-tilings ()
    "Identity tiling of every pure FT32 instruction onto FT32 host tiles."
    (insn-pair-tilings 'isa.ft32::ft32 (ft32-host) :result #'ft32-guest-result :uwidth t))

  (defun verify-ft32 (name plan dest traps samples)
    "Verify FT32 instruction NAME's tiled PLAN against FT32-EXECUTE on SAMPLES."
    (verify-insn-pair 'isa.ft32::ft32 (ft32-host) name plan dest traps samples))

  (define-isel-host :ft32
    :tiles #'ft32-tiles
    :leaf-p (getf (ft32-host) :leaf-p)
    :cost (lambda (op kind) (declare (ignore kind)) (isa.ft32:ft32-insn-cost-units op))
    :operand (getf (ft32-host) :operand))

  ;; Constant zero via LDK sext20(0) and unary negation as 0 - x (SUB + LDK 0)
  (defrewrite ft32-zero-is-sext20 ()
    0
    (wrap 32 (sext 20 0)))

  (defrewrite wrap-neg-is-zero-sub (w x)
    (wrap w (- x))
    (wrap w (- 0 x))))
