;;;; ir.lisp - xcc's shared IR (tools/xcc/src/ir.lisp): its declarations, and that they name every instruction
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The vocabulary a line an operation (the golden file is the list a front end is written against), then each
;;;; instruction of src/isa/cbc that no operation declares. "tail" is the optimizer's alone (opttail.lisp).

(in-package :xcc)

(dolist (op (reverse *ir-ops*))
  (destructuring-bind (name params insns doc) op
    (declare (ignore doc))
    (format t "~(~A~) ~(~A~) ~{~A~^ ~}~%" name params insns)))

(format t "undeclared:~{ ~A~}~%"
        (loop for (code name) in *cbc-insns*
              unless (some #'(lambda (op) (member name (third op) :test #'string=)) *ir-ops*)
                collect name))
