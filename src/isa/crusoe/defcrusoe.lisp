;;;; defcrusoe.lisp - compile-time opcode metadata registry for Transmeta Crusoe VLIW.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.crusoe)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *crusoe-opcodes* nil
    "Alist of registered Crusoe (slot . opcode) records: ((name slot opcode form verified-p doc) ...)."))

(defmacro defcrusoe (name slot opcode form verified-p &optional (doc ""))
  "Register Crusoe microcode operation metadata at compile/load time."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (let ((key (cons ,slot ,opcode)))
       (setq *crusoe-opcodes*
             (cons (list ',name ,slot ,opcode ,form ,verified-p ,doc)
                   (remove-if (lambda (e) (and (eq (second e) (car key))
                                               (= (third e) (cdr key))))
                              *crusoe-opcodes*)))
       ',name)))
