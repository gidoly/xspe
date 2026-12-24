;;;; graph.lisp - the graph of the picture of src/isa/ppu2c02/pixel.lisp against the processor's (tests/grv/rowsjudge.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(define-rows-judge nes-judge :rows sys.nes::nes-picture-rows :states sys.nes::nes-picture-of)
