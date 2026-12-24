;;;; graph.lisp - the graph of the picture of src/isa/gbppu/lcd.lisp against the processor's (tests/grv/rowsjudge.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(define-rows-judge gbc-judge :rows sys.gb::gb-lcd-rows :states sys.gb::gbc-picture)
