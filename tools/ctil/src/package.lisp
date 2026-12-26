;;;; package.lisp - the package of ctil in Lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ctil in Lisp (tools/btil/README.md): the transpiler written in the static subset, part by part,
;;;; beside btil's C. Its parts so far: the heap (heap.lisp), the reader into it (read.lisp, with the
;;;; numbers in rdnum.lisp) and the printer (print.lisp). They run in btil's evaluator and in ECL, and btil
;;;; lowers them into ctil as the engine ctilcore.

(defpackage :ctil
  (:use :cl :core)
  (:export
   ;; the reader (read.lisp)
   #:rd-reset #:rd-text-byte #:rd-read-all #:rd-failed #:rd-fail-arg #:rd-fail-arg2 #:rd-fail-line
   #:rd-heap-full #:rd-ntop #:rd-top #:rd-top-end #:rd-line #:nm-length #:nm-byte-at
   ;; the printer (print.lisp)
   #:pr-reset #:pr-print #:pr-out-byte
   ;; the lowerer (ltype.lisp, lower.lisp)
   #:lw-reset #:lw-lower #:lw-lower-engine #:lw-length #:lw-out-byte #:lw-failed #:lw-fail-line))
