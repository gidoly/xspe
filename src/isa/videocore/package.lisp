;;;; package.lisp - Package definition for Broadcom VideoCore IV scalar ISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.videocore
  (:use :cl :core)
  (:export #:vc4-cpu #:make-vc4-cpu #:vc4-cpu-p
           #:vc4-cpu-r #:vc4-cpu-preg #:vc4-cpu-pc #:vc4-cpu-npc
           #:vc4-cpu-exc #:vc4-cpu-exc-vec #:vc4-cpu-stop
           #:vc4-reg #:vc4-set-reg #:vc4-sr #:vc4-set-sr
           #:vc4-cond-p #:vc4-float6
           #:vc4-rd8 #:vc4-rd16 #:vc4-rd32
           #:vc4-wr8 #:vc4-wr16 #:vc4-wr32
           #:vc4-decode #:vc4-execute
           #:vc4-step #:vc4-run #:vc4-start #:vc4-reset
           #:vc4-assemble #:vc4-load-program
           #:+sr-v+ #:+sr-c+ #:+sr-n+ #:+sr-z+
           #:+sr-s+ #:+sr-i+ #:+sr-u+))
