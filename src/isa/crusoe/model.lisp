;;;; model.lisp - Transmeta Crusoe model family registry.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.crusoe)

(define-model-family crusoe)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun crusoe-models ()
    "Return the registered Crusoe model names in load order."
    (family-models 'crusoe)))
