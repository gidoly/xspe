;;;; package.lisp - the SYS.PS4 package: the PlayStation 4 machine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The PS4's own parts (src/sys/ps4/README.md), on top of the Orbis
;;;; family's shared area (OS.ORBIS, whose display.lisp has the scan-out
;;;; buffers and flips): how its display shows a buffer (display.lisp), its GPU's
;;;; submissions (gpu.lisp, the command processor being src/isa/pm4), its
;;;; libraries' HLE (hle/: VideoOut, Gnm), the run loop.

(defpackage :sys.ps4
  (:use :cl :core :lib :os.orbis :isa.pm4)
  (:export
    #:gpu-submit #:gpu-take-irq #:*gpu-submits*
    #:gpu-drawn-count #:gpu-skip-count #:gpu-dispatch-count #:gpu-dispatch-skip-count))
