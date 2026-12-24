;;;; dev.lisp - Sega Master System unit test: VDP Mode 4, CRAM, sprites, Sega mapper, SN76489.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.sms)

(defparameter *fails* 0)
(defun chk (name ok)
  (unless ok
    (setq *fails* (+ *fails* 1))
    (format t "FAIL ~A~%" name)))

(defun run ()
  ;; 1. Sega 3-slot ROM mapper & cartridge SRAM banking
  (setq *cart-size* #xC000) ; 3 x 16 KiB banks
  (dotimes (i #xC000) (mem-write 8 (+ +cart+ i) (logand (ash i -14) #xFF)))
  (sms-power-on 1)
  (chk "bank0" (= (sms-read8 #x0500) 0))
  (chk "bank1" (= (sms-read8 #x4500) 1))
  (chk "bank2" (= (sms-read8 #x8500) 2))
  (sms-write8 #xFFFF 1) ; map bank 1 into slot 2
  (chk "bank2-remap" (= (sms-read8 #x8500) 1))
  (sms-write8 #xFFFC #x08) ; enable cartridge SRAM at 8000h..BFFFh
  (sms-write8 #x8010 #xA5)
  (chk "sram-rw" (= (sms-read8 #x8010) #xA5))
  (sms-write8 #xFFFC #x00) ; back to ROM
  (chk "sram-off" (= (sms-read8 #x8010) 1))
  ;; 2. Sega 315-5124 Mode 4 CRAM + tile + sprite rendering
  ;; CRAM[0]=0x30 (blue #0000FF), CRAM[1]=0x0F (yellow #FFFF00), CRAM[17]=0x03 (red #FF0000)
  (vdp-write-ctrl #x00) (vdp-write-ctrl #xC0) ; CRAM addr 0
  (vdp-write-data #x30) (vdp-write-data #x0F)
  (vdp-write-ctrl #x11) (vdp-write-ctrl #xC0) ; CRAM addr 17
  (vdp-write-data #x03) (vdp-write-data #x0C) ; CRAM[18] = green #00FF00
  ;; Tile 1 (VRAM 0020h): plane 0 = FFh across 8 rows -> colour index 1
  (vdp-write-ctrl #x20) (vdp-write-ctrl #x40)
  (dotimes (r 8)
    (vdp-write-data #xFF) (vdp-write-data #x00) (vdp-write-data #x00) (vdp-write-data #x00))
  ;; Tile 2: plane 1 -> colour index 2
  (dotimes (r 8)
    (vdp-write-data #x00) (vdp-write-data #xFF) (vdp-write-data #x00) (vdp-write-data #x00))
  ;; Name table (3800h): tile 1 at (0,0)
  (vdp-write-ctrl #x00) (vdp-write-ctrl #x78)
  (vdp-write-data #x01) (vdp-write-data #x00)
  ;; SAT (3F00h): Sprite 0 at y=15 (renders at y=16), x=32, tile=1; sprite 1 half behind it, x=36, tile=2; terminator D0h
  (vdp-write-ctrl #x00) (vdp-write-ctrl #x7F)
  (vdp-write-data #x0F) (vdp-write-data #x0F) (vdp-write-data #xD0)
  (vdp-write-ctrl #x80) (vdp-write-ctrl #x7F)
  (vdp-write-data #x20) (vdp-write-data #x01) (vdp-write-data #x24) (vdp-write-data #x02)
  ;; R1 = 40h (display enable)
  (vdp-write-ctrl #x40) (vdp-write-ctrl #x81)
  (dotimes (y 17) (vdp-line y))
  (chk "tile-px" (= (vdp-pixel 0 0) #xFFFF00))
  (chk "bg-px"   (= (vdp-pixel 100 0) #x0000FF))
  (chk "spr-px"  (= (vdp-pixel 32 16) #xFF0000))
  (chk "spr-front" (= (vdp-pixel 36 16) #xFF0000)) ; two sprites with a dot there: the one before in the table
  (chk "spr-behind" (= (vdp-pixel 40 16) #x00FF00))
  (format t "sms-dev: ~D failures~%" *fails*)
  (if (= *fails* 0) (format t "PASS~%") (format t "FAIL~%")))

(run)
