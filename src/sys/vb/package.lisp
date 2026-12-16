;;;; package.lisp - the SYS.VB package: NEC V810 VUE, VIP, VSU, HW timer/gamepad, ROM/WRAM/SRAM.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.vb
  (:use :cl :core :lib :isa.v810)
  (:export
   #:*cpu* #:*now* #:*insns* #:*frames* #:*vb-stop* #:*frame-limit* #:*insn-limit*
   #:*cpi* #:*unmapped* #:*entry-pc* #:*stereo-mode* #:*rom-size* #:*rom-mask*
   #:*irq-pend* #:*vsu-samples* #:*vsu-last-l* #:*vsu-last-r* #:*audio-on* #:*vip-frames*
   #:vb-clock-usec #:vb-reset #:vb-boot #:vb-step #:vb-run
   #:+wram+ #:+wram-size+ #:+sram+ #:+sram-size+ #:+vip-fb+ #:+vip-chr+ #:+vip-dram+
   #:+screen+ #:+rom+ #:+rom-max+
   #:vb-read8 #:vb-read16 #:vb-read32 #:vb-write8 #:vb-write16 #:vb-write32 #:vb-peek32
   #:vb-irq-set #:vb-pending-irq-level
   #:vip-draw-frame #:vip-scanout #:vip-frame-event #:vsu-sample-event
   #:rom-load #:rom-parse-bytes
   #:vb-size #:screen-pixel #:vb-frame-hash #:vb-show #:vb-frame #:*hash-every*))
