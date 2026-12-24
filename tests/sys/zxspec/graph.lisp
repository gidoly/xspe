;;;; graph.lisp - the graph of the picture of src/isa/zxula against the processor's (tests/grv/rowsjudge.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(define-rows-judge zxspec-judge :rows sys.zxspec::zx-rows :states sys.zxspec::zx-picture-state)
