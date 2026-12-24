;;;; graph.lisp - the graph of the picture of src/isa/bbcvula against the processor's (tests/grv/rowsjudge.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(define-rows-judge bbc-judge :rows sys.bbcmicro::bbc-rows :states sys.bbcmicro::bbc-picture-state)
