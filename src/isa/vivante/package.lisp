;;;; package.lisp - Package definition for Vivante GCxxx unified shader ISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.vivante
  (:use :cl :core)
  (:export #:viv-gpu #:make-viv-gpu #:viv-gpu-p
           #:viv-gpu-code #:viv-gpu-code-len #:viv-gpu-temp #:viv-gpu-unif
           #:viv-gpu-internal #:viv-gpu-addr #:viv-gpu-call-stack #:viv-gpu-call-sp
           #:viv-gpu-pc #:viv-gpu-npc #:viv-gpu-killed #:viv-gpu-exc #:viv-gpu-stop
           #:viv-read-temp #:viv-write-temp #:viv-set-uniform #:viv-read-uniform
           #:viv-encode #:viv-assemble #:viv-load-program
           #:viv-pack-insn #:viv-decode #:viv-execute
           #:viv-step #:viv-run #:viv-start #:viv-reset
           #:viv-rd32 #:viv-wr32))
