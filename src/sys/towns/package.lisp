;;;; package.lisp - the FM Towns Marty machine package (sys.towns).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.towns
  (:use :cl :core :lib :isa.i386)
  (:export
   ;; constants & memory map
   #:+cpu-hz+ #:+frame-hz+ #:+frame-ticks+
   #:+ram-size+ #:+vram-size+ #:+sram-size+ #:+font-size+ #:+sysrom-size+ #:+cmos-size+
   #:+vram-base+ #:+sram-base+ #:+font-base+ #:+cmos-base+ #:+sysrom-base+
   #:+trap-base+ #:+trap-count+
   #:+screen-w+ #:+screen-h+ #:+screen-pixels+
   ;; scheduler & state
   #:*cpu* #:*ticks* #:*insns* #:*frames* #:*vblanks* #:*int-calls*
   #:*towns-stop* #:*frame-done* #:*exit-code* #:*frame-limit* #:*insn-limit* #:*hash-every*
   #:*unmapped-reads* #:*unmapped-writes* #:*port-unmapped*
   #:*console-buf* #:*console-len*
   #:*ram* #:*vram* #:*sram* #:*fb*
   #:towns-clock-usec
   ;; video & presentation
   #:*fb-w* #:*fb-h* #:*crtc* #:*vout* #:*spr-reg* #:*video-mode*
   #:*pal-r* #:*pal-g* #:*pal-b*
   #:grb555-to-xrgb8888 #:video-reset #:video-render #:video-fb-hash #:video-fb-pixel
   #:towns-size #:towns-screen-rgb #:towns-frame-hash #:towns-show #:towns-present-frame
   ;; hardware & I/O ports
   #:*pad1* #:*pad2* #:*power-off*
   #:hw-reset #:hw-port-in #:hw-port-out #:hw-set-pad
   ;; bus
   #:bus-reset #:phys-read #:phys-write #:lin-read #:lin-write #:towns-peek32
   ;; Towns OS / Phar Lap HLE
   #:*heap-ptr* #:*gdt-base* #:*idt-base*
   #:dos-reset #:dos-setup-pmode #:dos-handle-int
   ;; loader
   #:+stage-base+ #:*entry-pc* #:*entry-sp* #:*image-fmt* #:*image-size*
   #:towns-load-staged #:towns-load-bytes #:towns-load-file
   ;; machine lifecycle & run loop
   #:towns-reset #:towns-boot #:towns-step #:towns-run-frame #:towns-run))
