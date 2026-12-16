;;;; package.lisp - Package definition for Imagination PowerVR Rogue USC ISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.rogue
  (:use :cl :core)
  (:export #:rogue-usc #:make-rogue-usc #:rogue-usc-p
           #:rogue-usc-temp #:rogue-usc-vtxin #:rogue-usc-coeff #:rogue-usc-shared
           #:rogue-usc-pixout #:rogue-usc-idx #:rogue-usc-intern #:rogue-usc-global
           #:rogue-usc-p0 #:rogue-usc-pe #:rogue-usc-pc #:rogue-usc-npc #:rogue-usc-link
           #:rogue-usc-code #:rogue-usc-code-len #:rogue-usc-exc #:rogue-usc-stop
           #:rogue-read-reg #:rogue-write-reg #:rogue-const-val #:rogue-cc-active-p
           #:rogue-encode-igrp #:rogue-assemble #:rogue-load-program
           #:rogue-step #:rogue-run #:rogue-start #:rogue-reset
           #:rogue-rd32 #:rogue-wr32))
