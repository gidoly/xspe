;;;; package.lisp - the ISA.TMS9900 package: Texas Instruments TMS9900 16-bit CPU.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.tms9900
  (:use :cl :core)
  (:export
    #:tms9900 #:make-tms9900 #:tms9900-p #:copy-tms9900
    #:tms9900-wp #:tms9900-pc #:tms9900-npc #:tms9900-st
    #:tms9900-idle #:tms9900-irq-pend #:tms9900-irq-level
    #:tms9900-cycles #:tms9900-exc #:tms9900-refused
    #:+st-lgt+ #:+st-agt+ #:+st-eq+ #:+st-c+ #:+st-ov+ #:+st-op+ #:+st-x+ #:+st-im-mask+
    ;; bus & CRU callbacks (bus.lisp), redefined by machines
    #:*tms9900-cru-bits*
    #:tms9900-read8 #:tms9900-write8 #:tms9900-read16 #:tms9900-write16
    #:tms9900-cru-read #:tms9900-cru-write
    ;; workspace register helpers & guest execution (exec.lisp)
    #:tms9900-reg-read #:tms9900-reg-write
    #:tms9900-decode #:tms9900-execute
    #:tms9900-reset #:tms9900-irq #:tms9900-step #:tms9900-run
    ;; compile-time assembler (asm.lisp)
    #:tms9900-assemble))
