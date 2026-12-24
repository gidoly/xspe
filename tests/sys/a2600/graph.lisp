;;;; graph.lisp - the graph of the picture of src/isa/tia/pixel.lisp against the processor's (tests/grv/rowsjudge.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(define-rows-judge a2600-judge :rows sys.a2600::tia-picture-rows :states sys.a2600::tia-picture-of)
