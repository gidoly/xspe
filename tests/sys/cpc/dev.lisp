;;;; dev.lisp - Amstrad CPC hardware unit tests: Gate Array, CRTC, 128 KiB RAM banking, PPI/PSG.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.cpc)

(defparameter *fails* 0)

(defun chk (name got want)
  (when (/= got want)
    (setq *fails* (+ *fails* 1))
    (format t "FAIL ~A: got ~8,'0X want ~8,'0X~%" name got want)))

(defun run-dev ()
  (setq *lrom-size* 0 *urom-size* 0 *audio-on* 0)
  (cpc-power-on 1)

  ;; 1. Gate Array pen/ink & Mode 1 VRAM scanout
  (isa.z80::z80-io-write8 #x7F00 #x03) ; select pen 3
  (isa.z80::z80-io-write8 #x7F00 #x4C) ; ink = bright red (0Ch -> FF0000h)
  (isa.z80::z80-io-write8 #x7F00 #x8D) ; Mode 1, ROMs off
  (cpc-write8 #xC000 #xFF)            ; all 4 pixels in byte 0 = pen 3
  (ga-render-line 0)
  (chk "mode1-pix0" (ga-pixel 0 0) #xFF0000)
  ;; a line shows memory and inks as they were when it was drawn
  (ga-render-line 1)
  (cpc-write8 #xC000 0)
  (ga-render-line 2)
  (isa.z80::z80-io-write8 #x7F00 #x00) ; select pen 0
  (isa.z80::z80-io-write8 #x7F00 #x4B) ; ink = bright white
  (ga-render-line 3)
  (chk "line-1-stays" (ga-pixel 0 1) #xFF0000)
  (chk "line-2-written" (ga-pixel 0 2) #x000080)
  (chk "line-3-inked" (ga-pixel 0 3) #xFFFFFF)

  ;; 2. 128 KiB CPC 6128 RAM banking (C4h maps Bank 4 into 4000h-7FFFh)
  (cpc-write8 #x4010 #x11)            ; bank 1
  (isa.z80::z80-io-write8 #x7F00 #xC4) ; cfg 4: 4000h -> bank 4
  (cpc-write8 #x4010 #x44)
  (chk "bank4-read" (cpc-read8 #x4010) #x44)
  (isa.z80::z80-io-write8 #x7F00 #xC0) ; back to linear cfg 0
  (chk "bank1-back" (cpc-read8 #x4010) #x11)

  ;; 3. MC6845 CRTC R12/R13 write & readback via BCxx/BDxx/BFxx
  (isa.z80::z80-io-write8 #xBC00 12)
  (isa.z80::z80-io-write8 #xBD00 #x30)
  (chk "crtc-r12" (isa.z80::z80-io-read8 #xBF00) #x30)

  ;; 4. AY-3-8912 programming via i8255 PPI Port A (F4xx) & Port C (F6xx)
  (isa.z80::z80-io-write8 #xF400 0)
  (isa.z80::z80-io-write8 #xF600 #xC0) ; latch addr 0
  (isa.z80::z80-io-write8 #xF600 #x00)
  (isa.z80::z80-io-write8 #xF400 #x2A)
  (isa.z80::z80-io-write8 #xF600 #x80) ; write data 2Ah
  (isa.z80::z80-io-write8 #xF600 #x00)
  (chk "psg-r0" (aref *ay-regs* 0) #x2A)

  (say 0 "cpc_dev: " (udec *fails*) " failures"))

(run-dev)
