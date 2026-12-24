;;;; graph.lisp - the picture's graph on the CPU against the machine's rows (tests/sys/md/picture.lisp's states).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(define-rows-judge md-judge :rows sys.md::md-vdp-rows :states sys.md::md-picture)
