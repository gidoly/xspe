;;;; sm89-enctab.lisp - minimal SM89 encoding table macro for host-only SM89 builds (e.g. sm53/sm86 guest + d3dkmt_nv host).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nvsass)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *sm89-encodings* nil "((name encoding sail form docsass) ...), the last defined first")
  (defun sm89-encodings () (reverse *sm89-encodings*)))

(defmacro defsm89enc (name encoding &key sail form docsass)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (push (list ',name ,encoding ,sail ,form ,docsass) *sm89-encodings*)))
