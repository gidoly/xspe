;;;; package.lisp - the SYS.PS5 package: the PlayStation 5 machine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One package for the machine's own files (src/sys/ps5/README.md): what
;;;; the PS5 changes on top of the Orbis loader, CPU, display and kernel it
;;;; shares with the PS4 (OS.ORBIS): how its display lays out and shows a
;;;; buffer (display.lisp), its own libraries' HLE (hle/).

(defpackage :sys.ps5
  (:use :cl :core :lib :os.orbis :isa.pm4)
  (:export
    #:gpu-submit #:gpu-take-irq #:*gpu-submits* #:*gpu-flips*
    #:*gpu-draws* #:*gpu-skips* #:*gpu-dispatches* #:*gpu-dispatch-skips*
    #:*gpu-last-vs-bytes* #:*gpu-last-fs-bytes* #:*gpu-last-cs-bytes*))
