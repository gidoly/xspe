;;;; dev.lisp - ZX Spectrum 48K hardware unit tests: ROM/RAM, ULA, keyboard matrix, Kempston.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.zxspec)

(defparameter *fails* 0)

(defun chk (name got want)
  (when (/= got want)
    (setq *fails* (+ *fails* 1))
    (format t "FAIL ~A: got ~8,'0X want ~8,'0X~%" name got want)))

(defun zx-picture (a b)
  "the picture's lines A to B begin"
  (declare (type u32 a b))
  (do ((y a (+ y 1))) ((> y b)) (ula-render-line (+ +first-vis-line+ y)))
  nil)

(defun run-dev ()
  (setq *rom-size* 0 *sna-loaded* 0 *audio-on* 0)
  (zx-power-on 1)

  ;; 1. ROM write-protection vs 48 KiB RAM read/write
  (let ((orig (isa.z80::z80-bus-read8 #x0000)))
    (isa.z80::z80-bus-write8 #x0000 #xAA)
    (chk "rom-ro" (isa.z80::z80-bus-read8 #x0000) orig))
  (isa.z80::z80-bus-write8 #x8000 #x5A)
  (chk "ram-rw" (isa.z80::z80-bus-read8 #x8000) #x5A)

  ;; 2. Port FEh border & EAR write + 8x5 keyboard half-row scan
  (isa.z80::z80-io-write8 #x00FE #x12) ; border=2 (red), EAR=1
  (chk "border" *ula-border* 2)
  (chk "ear" *ula-ear* 1)
  (zx-key-row-set 0 #x1E) ; row 0 (A8=0 -> port FEFEh), bit 0 pressed
  (chk "kbd-r0" (logand (isa.z80::z80-io-read8 #xFEFE) #x1F) #x1E)
  (chk "kbd-r1" (logand (isa.z80::z80-io-read8 #xFDFE) #x1F) #x1F)

  ;; 3. Kempston joystick (port 1Fh)
  (zx-kempston-set #x0091) ; Fire (0) + Up (4) + Right (7) -> 0x19
  (chk "kempston" (isa.z80::z80-io-read8 #x001F) #x19)

  ;; 4. Non-linear bitmap + bright attribute rendering (the picture's line 24 is paper line 0)
  (isa.z80::z80-bus-write8 #x4000 #x80) ; leftmost pixel set
  (isa.z80::z80-bus-write8 #x5800 #x4E) ; bright yellow(6) ink on bright blue(1) paper
  (zx-picture 0 64)
  (chk "ula-border" (screen-pixel 0 24) #xD70000) ; normal red border
  (chk "ula-ink" (screen-pixel 32 24) #xFFFF00)   ; bright yellow ink
  (chk "ula-paper" (screen-pixel 33 24) #x0000FF) ; bright blue paper

  ;; 5. A line keeps what it saw: the bytes and the border that change on the way down show from the next line on,
  ;; in each third of the bitmap and in the last row of cells
  (setq *frames* 16)                                  ; the flash's second half
  (dolist (a '(#x4100 #x4020 #x4800 #x5000 #x57FF)) (isa.z80::z80-bus-write8 a #x01))  ; lines 1, 8, 64, 128, 191
  (isa.z80::z80-bus-write8 #x5AFF #x07)               ; the last cell: white on black
  (zx-picture 0 24)                                   ; a new picture, to paper line 0
  (isa.z80::z80-bus-write8 #x5800 #x8A)               ; the first cell again: FLASH, red ink on blue paper
  (zx-picture 25 104)                                 ; to paper line 80
  (isa.z80::z80-io-write8 #x00FE #x04)                ; the border green
  (isa.z80::z80-bus-write8 #x57FF #x80)               ; line 191's byte, not seen yet
  (zx-picture 105 239)
  (chk "line-0-before" (screen-pixel 32 24) #xFFFF00)
  (chk "line-1-flash" (screen-pixel 39 25) #x0000D7)  ; bit set, swapped: blue
  (chk "line-1-flash-off" (screen-pixel 32 25) #xD70000)
  (chk "line-8" (screen-pixel 39 32) #x000000)        ; row 1: ink and paper black
  (chk "border-above" (screen-pixel 0 104) #xD70000)
  (chk "border-below" (screen-pixel 319 105) #x00D700)
  (chk "border-last" (screen-pixel 319 239) #x00D700)
  (chk "line-191-ink" (screen-pixel 280 215) #xD7D7D7)
  (chk "line-191-paper" (screen-pixel 287 215) #x000000)
  (chk "border-under-paper" (screen-pixel 32 216) #x00D700)
  (chk "border-first" (screen-pixel 0 0) #xD70000)

  (say 0 "zxspec_dev: " (udec *fails*) " failures"))

(run-dev)
