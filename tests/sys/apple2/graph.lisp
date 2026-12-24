;;;; graph.lisp - the graph of the picture of src/isa/apple2video against the processor's (tests/grv/rowsjudge.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(define-rows-judge apple2-judge :rows sys.apple2::a2-rows :states sys.apple2::a2-picture)
