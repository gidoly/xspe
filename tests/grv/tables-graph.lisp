;;;; tables-graph.lisp - the graph of the picture of tables.lisp against the processor's (rowsjudge.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(define-rows-judge tables-judge :rows test.tables::tabling-rows :states test.tables::tabling-states)
