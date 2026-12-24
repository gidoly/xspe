;;;; package.lisp - the SYS.SMS package: Sega Master System.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.sms
  (:use :cl :core :lib :isa.z80 :dev.audio.sn76489)
  (:export
    #:+ram+ #:+sram+ #:+cart+ #:+cart-max+ #:+screen-w+ #:+screen-h+
    #:*cpu* #:*cycles* #:*insns* #:*frames* #:*frame-limit* #:*insn-limit*
    #:*scanline* #:*sms-stop* #:*frame-done* #:*cart-size*
    #:*hash-every* #:*audio-on* #:*audio-samples* #:*audio-nonzero*
    #:*bank0* #:*bank1* #:*bank2* #:*ram-ctrl*
    #:*vdp-vram* #:*vdp-cram* #:*vdp-regs*
    #:vdp-reset #:vdp-write-ctrl #:vdp-write-data #:vdp-read-status #:vdp-read-data
    #:vdp-line #:vdp-pixel #:vdp-irq-p
    #:sms-read8 #:sms-write8 #:sms-pad-set #:sms-clock-usec
    #:cart-load #:sms-power-on #:sms-step #:sms-run
    #:sms-size #:sms-frame-hash #:sms-show #:sms-frame))
