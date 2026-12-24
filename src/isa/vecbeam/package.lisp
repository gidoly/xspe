;;;; package.lisp - the ISA.VECBEAM package: a vector screen's beam, as instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.vecbeam
  (:use :cl :core)
  (:export #:vector-beam #:make-vector-beam #:vb-x #:vb-y #:vb-dac-x #:vb-dac-y #:vb-z #:vb-w #:vb-h #:vb-dt
           #:vb-x0 #:vb-y0 #:vb-x1 #:vb-y1 #:vb-px #:vb-py #:vb-bright #:vb-cur #:vb-keep #:vb-done
           #:beam-step #:+beam-integrate+ #:+beam-line+ #:+beam-walk+ #:+beam-plot+))
