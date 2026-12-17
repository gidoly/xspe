;;;; defsm.lisp - SM53 encodings (generated, gen/enc.lisp) and DEFSM53, an instruction's semantics on its encoding.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; tools/sailscaf writes gen/enc.lisp from ScarletNX's Sail and its decode
;;;; file (src/nx/gpu/shader/sail, sm53.decode), one line per form:
;;;;
;;;;   (defsm53enc iadd-r "0101110000010. avg:2 cc:1 ... x:1 ... rb:8 pred-not:1 pred:3 ra:8 rd:8"
;;;;     :sail "execute_IADD" :form 0)
;;;;
;;;; The opcode's fixed bits are the decode file's (bits 63-48); a field is a
;;;; bit range the Sail reads under that form. Its name is the manual's
;;;; (rd, ra, rb, cbuf-bank, cbuf-offset, imm, imm-sign; pred and pred-not,
;;;; the guard predicate of every instruction), else the Sail's comment's
;;;; word (tools/sailscaf/sm53.names), else its place (bN one bit at N, fNwW
;;;; W bits from N). DEFSM53ENC records it. The semantics are written by hand
;;;; from gen/stubs.lisp (DEFSM53 takes the encoding from the table), as
;;;; RV64's DEFRV does.

(in-package :isa.nvsass)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *sm53-encodings* nil "((name encoding sail form) ...), the last defined first")

  (defun sm53-encoding (name)
    (or (second (assoc name *sm53-encodings*))
        (error "no SM53 encoding ~S in src/isa/sm53/gen" name)))

  (defun sm53-encodings () (reverse *sm53-encodings*)))

(defmacro defsm53enc (name encoding &key sail form)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *sm53-encodings* (cons (list ',name ,encoding ,sail ,form)
                                  (remove ',name *sm53-encodings* :key #'first)))
     ',name))

(defmacro defsm53 (name &rest options-and-body)
  `(definsn sm53 ,name ,(sm53-encoding name) ,@options-and-body))
