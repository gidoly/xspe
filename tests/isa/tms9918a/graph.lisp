;;;; graph.lisp - the graph of the picture of src/isa/tms9918a/pixel.lisp against the processor's (tests/grv/rowsjudge.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(define-rows-judge tms-judge :rows dev.video.tms9918::tms-rows :states dev.video.tms9918::tms-picture)
