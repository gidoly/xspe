;;;; prop1.lisp - the Propeller 1 as an isel host: its tiles, from the DEFPROP1-OP semantics, for any guest.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The host layer of src/isa/prop1 (docs/isa.md, "As a host"), made by the
;;;; builder that every DEFINSN host shares (host.lisp: INSN-HOST,
;;;; HOST-INSN-TILE, DEFREGS :codes), with what is the cog's own:
;;;;
;;;;  - The registers are the cog's longs $000-$1EF (:reg n). The special
;;;;    registers $1F0-$1FF are never a host's register: the guest
;;;;    assumptions number the register fields from 1.
;;;;  - A tile is the instruction with WR, without WZ and WC, with S a
;;;;    register (I = 0) and CON = always (1111). The clocks and pipeline
;;;;    control (CLOCKS, WBEN, WBADDR) fall away via DEFREGS :codes, WBVAL is
;;;;    the pending write into D, and PARITY32 / REV32 are pure (*PURE-FNS*).
;;;;  - An instruction whose value reads a flag (ADDX, MUXC, SUMC ...), the
;;;;    hub (RDLONG ...) or the counter is no tile, nor one that jumps.
;;;;
;;;; Prices: the Master Table's clocks (4 for each tile).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(prop1-insn-result prop1-host prop1-tiles prop1-prop1-tilings verify-prop1))

  (defparameter *prop1-tile-assumptions*
    '((isa.prop1::con . 15) (isa.prop1::r . 1) (isa.prop1::i . 0) (isa.prop1::z . 0) (isa.prop1::c . 0))
    "a tile's effects: CON = always, WR, S a register, no WZ, no WC")

  (defparameter *prop1-pure* '(isa.prop1::parity32 isa.prop1::rev32)
    "pure helpers of the Propeller 1 semantics (*PURE-FNS*)")

  (defun prop1-wb-key (w insn)
    (declare (ignore insn))
    (when (equal (car w) '(:place (:rf isa.prop1::wbval))) '(:reg isa.prop1::d)))

  (defun prop1-insn-result (insn)
    (let ((*pure-fns* (append *prop1-pure* *pure-fns*)))
      (host-insn-result insn :assume *prop1-tile-assumptions* :result-key #'prop1-wb-key)))

  (defun prop1-tiles ()
    (let ((*pure-fns* (append *prop1-pure* *pure-fns*)))
      (insn-tiles 'isa.prop1:prop1 nil :assume *prop1-tile-assumptions* :result-key #'prop1-wb-key)))

  (defun prop1-host ()
    "the host table (tile.lisp) of the Propeller 1"
    (insn-host 'isa.prop1:prop1
               :tiles #'prop1-tiles
               :cost (lambda (op kind) (declare (ignore op kind)) 4)))

  (defun prop1-prop1-tilings ()
    "for each Propeller 1 instruction with a tile's form: (name cost plan dest guards traps)"
    (insn-pair-tilings 'isa.prop1:prop1 (prop1-host)
                       :result (insn-pair-result-from #'prop1-insn-result) :uwidth t))

  (defun verify-prop1 (name plan dest traps samples)
    (verify-insn-pair 'isa.prop1:prop1 (prop1-host) name plan dest traps samples)))
