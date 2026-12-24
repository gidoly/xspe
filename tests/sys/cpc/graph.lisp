;;;; graph.lisp - the graph of the picture of src/isa/cpcga against the processor's (tests/grv/rowsjudge.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(define-rows-judge cpc-judge :rows sys.cpc::cpc-rows :states sys.cpc::cpc-picture-state)
