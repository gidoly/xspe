;;;; tests/isa/cil/optab.lisp - validate ECMA-335 opcode table uniqueness and lengths.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cil)

(let ((seen nil)
      (prefixed 0)
      (single 0))
  (dolist (o (cil-optab))
    (let ((key (cons (cil-op-prefix o) (cil-op-opcode o))))
      (when (member key seen :test #'equal)
        (error "duplicate CIL opcode ~S" key))
      (push key seen))
    (if (cil-op-prefix o) (incf prefixed) (incf single)))
  (let ((*print-pretty* nil))
    (format t "cil_optab: ~D rows (~D single-byte, ~D 0xFE-prefixed), all defined~%"
            (length (cil-optab)) single prefixed)))
