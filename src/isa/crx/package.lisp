;;;; package.lisp - the ISA.CRX package: National Semiconductor CompactRISC CRX.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.crx
  (:use :cl :core)
  (:export
   #:crx-cpu
   #:make-crx-cpu
   #:crx-cpu-p
   #:copy-crx-cpu
   #:crx-cpu-r
   #:crx-cpu-u
   #:crx-cpu-hi
   #:crx-cpu-lo
   #:crx-cpu-uhi
   #:crx-cpu-ulo
   #:crx-cpu-psr
   #:crx-cpu-intbase
   #:crx-cpu-isp
   #:crx-cpu-cfg
   #:crx-cpu-cpcfg
   #:crx-cpu-cen
   #:crx-cpu-pc
   #:crx-cpu-npc
   #:crx-cpu-exc
   #:crx-cpu-exc-vec
   #:crx-cpu-stop
   #:+psr-c+ #:+psr-t+ #:+psr-l+ #:+psr-u+ #:+psr-f+
   #:+psr-z+ #:+psr-n+ #:+psr-e+ #:+psr-p+ #:+psr-i+
   #:+exc-none+ #:+exc-illegal+ #:+exc-trap+ #:+exc-halt+ #:+exc-div-zero+ #:+exc-priv+
   #:defcrx
   #:crx-cond-p
   #:crx-cst4
   #:crx-decode
   #:crx-execute
   #:crx-fetch
   #:crx-insn-length
   #:crx-step
   #:crx-run
   #:crx-start
   #:crx-reset
   #:crx-enc16
   #:crx-enc32
   #:crx-enc48))
