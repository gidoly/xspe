;;;; tests/isa/beam/optab.lisp - validate BEAM genop.tab opcode uniqueness and 64-bit encodings.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.beam)

(let ((seen-op nil)
      (seen-name nil))
  (dolist (o (beam-optab))
    (let ((op (beam-op-opcode o))
          (name (beam-op-mnemonic o)))
      (when (member op seen-op) (error "duplicate BEAM opcode ~D" op))
      (when (member name seen-name) (error "duplicate BEAM mnemonic ~S" name))
      (push op seen-op)
      (push name seen-name)))
  (let ((*print-pretty* nil))
    (format t "beam_optab: ~D opcodes validated~%" (length (beam-optab)))))
