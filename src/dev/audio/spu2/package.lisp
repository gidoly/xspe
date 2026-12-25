;;;; package.lisp - the DEV.AUDIO.SPU2 package: the PS2's sound processor, as its IOP sees it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.audio.spu2
  (:use :cl :core :lib :dev.audio.spu)
  (:export
    #:spu2 #:make-spu2 #:spu2-ram #:spu2-regs #:+spu2-never+ #:+spu2-batch+
    #:spu2-reset #:spu2-read16 #:spu2-write16 #:spu2-dma-start #:spu2-advance #:spu2-to-event
    #:spu2-take-irq #:spu2-take-dma-ends #:spu2-tsa #:spu2-statx #:spu2-out #:spu2-out-n
    #:spu2-voices0 #:spu2-voices1
    #:spu2-sample #:spu2-batch-run #:spu2-batch-safe-p #:adma-sample
    #:spu2-cap #:spu2-mixl #:spu2-mixr #:spu2-wetl #:spu2-wetr #:spu2-inl #:spu2-inr
    #:spu2-irq #:spu2-dma-ends #:spu2-filled #:spu2-play #:spu2-left #:spu2-fill #:spu2-src #:spu2-pending))
