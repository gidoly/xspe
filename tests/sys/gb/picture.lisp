;;;; picture.lisp - random states of the Game Boy's picture (tests/grv/picstates.lisp), written through the bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;; given: *lcdc* 80: a line is drawn with the LCD on (PPU-DOT, PPU-TICK)
;; given: *win-y-hit* FE: PPU-DOT sets it to 1 and clears it
;; given: *nobj* F0: OAM-SCAN stops at 10
;; given: *objs* C0: OAM-SCAN puts numbers below 40
;; given: *cgb* FF: the Game Boy's model has no colour mode (BOOT: 0 with +GB-COLOR+ 0)
;; given: *opri*: only the Color's mode reads it
;; given: *bg-pal*: nor its palettes
;; given: *obj-pal*: nor its palettes
;; given: (= +gb-color+ 0): the model's constant, 0 here
;; given: (= cgb 1): +GB-COLOR+ 0, never the Color's mode
;; given: (logbitp 7 battr): the map's attributes are the Color's
;; given: (logbitp 6 battr): the same
;; given: (logbitp 5 battr): the same
;; given: (logbitp 3 battr): the same
;; given: (logbitp 3 a): the object's bank is the Color's
;; given: (= *opri* 0): read only when +GB-COLOR+ is 1
;; given: (= oc 0): the same branch
;; given: (/= oc 0): in the Color's branches only (the Game Boy's is met)
;; given: (= bgc 0): the same
;; given: (logbitp 7 oa): the same
;; given: (logbitp 4 oa): the same

;; equal: = as /= in (win (and (logbitp 5: on a Game Boy with LCDC bit 0 clear the whole map is colour 0, window or not; the gbc sweep finds it
;; equal: 7 as 6 in (win (and (logbitp 5: on a Game Boy with LCDC bit 0 clear the whole map is colour 0, window or not; the gbc sweep finds it
;; equal: 7 as 8 in (win (and (logbitp 5: on a Game Boy with LCDC bit 0 clear the whole map is colour 0, window or not; the gbc sweep finds it
;; equal: 1 as 2 in (win (and (logbitp 5: on a Game Boy with LCDC bit 0 clear the whole map is colour 0, window or not; the gbc sweep finds it
;; equal: 0 as 1 in (win (and (logbitp 5: on a Game Boy with LCDC bit 0 clear the whole map is colour 0, window or not
;; equal: 3 as 4 in (win (and (logbitp 5: a WX past 166 puts the window right of dot 159, so the bound changes no pixel
;; equal: 166 as 167 in (win (and (logbitp 5: a WX past 166 puts the window right of dot 159, so the bound changes no pixel
;; equal: 0 as 1 in (:backdrop (if on: with the LCD on the map covers every dot, and the backdrop is not seen
;; equal: 64 as 65 in (:backdrop (if on: colour-rgb gives white for every number from 64
;; equal: = as /= in (attr (if (= (r 7): a Game Boy does not write VRAM's bank 1, and only the Color's mode reads ATTR's bit 0; the gbc sweep finds it
;; equal: 7 as 6 in (attr (if (= (r 7): a Game Boy does not write VRAM's bank 1, and only the Color's mode reads ATTR's bit 0; the gbc sweep finds it
;; equal: 7 as 8 in (attr (if (= (r 7): a Game Boy does not write VRAM's bank 1, and only the Color's mode reads ATTR's bit 0; the gbc sweep finds it
;; equal: 1 as 2 in (attr (if (= (r 7): a Game Boy does not write VRAM's bank 1, and only the Color's mode reads ATTR's bit 0; the gbc sweep finds it
;; equal: #x2000 as 0 in (attr (if (= (r 7): a Game Boy does not write VRAM's bank 1, and only the Color's mode reads ATTR's bit 0; the gbc sweep finds it
;; equal: #x2000 as 8193 in (attr (if (= (r 7): a Game Boy does not write VRAM's bank 1, and only the Color's mode reads ATTR's bit 0; the gbc sweep finds it
;; equal: 0 as 1 in (attr (if (= (r 7): a Game Boy does not write VRAM's bank 1, and only the Color's mode reads ATTR's bit 0
;; equal: 3 as 2 in (:cell tile (+ (if (or: ATTR is 0 on a Game Boy: it is read only when (r 7) is 1; the gbc sweep finds it
;; equal: 3 as 4 in (:cell tile (+ (if (or: ATTR is 0 on a Game Boy: it is read only when (r 7) is 1; the gbc sweep finds it
;; equal: 512 as 513 in (:cell tile (+ (if (or: ATTR is 0 on a Game Boy: it is read only when (r 7) is 1; the gbc sweep finds it
;; equal: 5 as 6 in :flip-x (logbitp 5: ATTR is 0 on a Game Boy: it is read only when (r 7) is 1; the gbc sweep finds it
;; equal: 6 as 7 in :flip-x (logbitp 5: ATTR is 0 on a Game Boy: it is read only when (r 7) is 1; the gbc sweep finds it
;; equal: 1 as 2 in (:colour (if (= (r 7): (r 7) is 0 on a Game Boy (the given *cgb*), so this is not reached or cannot differ; the gbc sweep finds it
;; equal: 4 as 5 in (+ (* 4 (logand attr 7)) dot): (r 7) is 0 on a Game Boy (the given *cgb*), so this is not reached or cannot differ; the gbc sweep finds it
;; equal: 7 as 6 in (+ (* 4 (logand attr 7)) dot): (r 7) is 0 on a Game Boy (the given *cgb*), so this is not reached or cannot differ; the gbc sweep finds it
;; equal: 7 as 8 in (+ (* 4 (logand attr 7)) dot): (r 7) is 0 on a Game Boy (the given *cgb*), so this is not reached or cannot differ; the gbc sweep finds it
;; equal: 7 as 6 in (:rank (if (or: ATTR is 0 on a Game Boy: it is read only when (r 7) is 1; the gbc sweep finds it
;; equal: 7 as 8 in (:rank (if (or: ATTR is 0 on a Game Boy: it is read only when (r 7) is 1; the gbc sweep finds it
;; equal: 1 as 2 or 3 or 4 or 5 in (:rank (if (or: ATTR is 0 on a Game Boy: it is read only when (r 7) is 1; the gbc sweep finds it
;; equal: 10 as 11 in (:most 10): OAM-SCAN picks 10 at most (the given *nobj*)
;; equal: and as or in (:order (if (and: (r 9) is 0 and (r 8) is 1 on a Game Boy (no other value can be written), so the order is by X whatever this says; the gbc sweep finds it
;; equal: = as /= in (:order (if (and: (r 9) is 0 and (r 8) is 1 on a Game Boy (no other value can be written), so the order is by X whatever this says; the gbc sweep finds it
;; equal: 9 as 10 in (:order (if (and: (r 9) is 0 and (r 8) is 1 on a Game Boy (no other value can be written), so the order is by X whatever this says; the gbc sweep finds it
;; equal: 1 as 2 in (:order (if (and: (r 9) is 0 and (r 8) is 1 on a Game Boy (no other value can be written), so the order is by X whatever this says; the gbc sweep finds it
;; equal: 8 as 9 in (:order (if (and: (r 9) is 0 and (r 8) is 1 on a Game Boy (no other value can be written), so the order is by X whatever this says; the gbc sweep finds it
;; equal: 0 as 1 in (:order (if (and: (r 9) is 0 and (r 8) is 1 on a Game Boy (no other value can be written), so the order is by X whatever this says
;; equal: 1 as 2 in (:cell tile (+ (if (and: (r 7) is 0 on a Game Boy (the given *cgb*), so this is not reached or cannot differ; the gbc sweep finds it
;; equal: 3 as 2 in (:cell tile (+ (if (and: (r 7) is 0 on a Game Boy (the given *cgb*), so this is not reached or cannot differ; the gbc sweep finds it
;; equal: 3 as 4 in (:cell tile (+ (if (and: (r 7) is 0 on a Game Boy (the given *cgb*), so this is not reached or cannot differ; the gbc sweep finds it
;; equal: 512 as 513 in (:cell tile (+ (if (and: (r 7) is 0 on a Game Boy (the given *cgb*), so this is not reached or cannot differ; the gbc sweep finds it
;; equal: 1 as 2 in (:colour (+ 32: (r 7) is 0 on a Game Boy (the given *cgb*), so this is not reached or cannot differ; the gbc sweep finds it
;; equal: 4 as 5 in (+ (if (logbitp 4 attr) 4 0): the 4 added picks the palette, which a Game Boy's colour (the number mod 4) does not read
;; equal: vram as vram^256 in (attr (if (= (r 7): the map's attributes are read only when (r 7) is 1, which a Game Boy's is not; the gbc sweep finds it
;; equal: vram as vram^8192 in (attr (if (= (r 7): the same

(in-package :sys.gb)

(defun picture-reg (a v) (declare (type u32 a v)) (gb-write8 a (logand v 255)) nil)

(defun picture-vram (bank)
  "VRAM's bank BANK: cells with whole rows of one colour among random ones, and two maps"
  (declare (type u32 bank))
  (when (= +gb-color+ 1) (picture-reg #xFF4F bank))
  (dotimes (i 3072)
    (let ((kind (random-below 4)) (v (random-bits)))
      (declare (type u32 kind v))
      (gb-write8 (+ #x8000 (* 2 i)) (logand (case kind (0 0) (1 #xFF) (t v)) 255))
      (gb-write8 (+ #x8001 (* 2 i)) (logand (case kind (0 0) (1 (ash v -8)) (t (ash v -16))) 255))))
  (dotimes (i 2048) (gb-write8 (+ #x9800 i) (logand (random-bits) 255)))
  nil)

(defun picture-sprites (near)
  "a table of objects, most of them on a few lines about NEAR, several at the same X"
  (declare (type u32 near))
  (dotimes (n 40)
    (let ((a (+ #xFE00 (* 4 n))))
      (declare (type u32 a))
      (gb-write8 a (logand (random-of (random-bits) (+ near (random-below 16)) (+ near (random-below 4)) (+ near (random-below 40))) 255))
      (gb-write8 (+ a 1) (logand (random-of (random-bits) (random-below 24) (+ 150 (random-below 24)) (+ 40 (random-below 6))) 255))
      (gb-write8 (+ a 2) (logand (random-bits) 255))
      (gb-write8 (+ a 3) (logand (random-bits) 255))))
  nil)

(defun picture-palettes ()
  "the registers of the shades, and on the Color its two memories of colours"
  (picture-reg #xFF47 (random-bits))
  (picture-reg #xFF48 (random-bits))
  (picture-reg #xFF49 (random-bits))
  (when (= +gb-color+ 1)
    (picture-reg #xFF68 #x80)
    (dotimes (i 64) (picture-reg #xFF69 (random-bits)))
    (picture-reg #xFF6A #x80)
    (dotimes (i 64) (picture-reg #xFF6B (random-bits))))
  nil)

(defun picture-scroll ()
  (picture-reg #xFF42 (random-bits))
  (picture-reg #xFF43 (random-bits))
  (picture-reg #xFF4A (random-of (random-below 144) (random-below 8) (random-near 143) (random-bits)))
  (picture-reg #xFF4B (random-of (random-below 8) (random-near 7) (random-near 166) (random-bits)))
  nil)

(defvar *picture-changes* 0)
(defvar *picture-off* 0 "1: the LCD is turned off in the middle of this picture")

(define-picture-states gb-picture
  :size (160 144) :states 24
  :state ((k)
          (setq *cgb* (if (and (= +gb-color+ 1) (/= (logand k 3) 3)) 1 0) *dma-active* 0 *ppu-mode* 0 *lcdc* 0 *win-line* 0 *win-y-hit* 0
                *picture-off* (if (= (logand k 7) 5) 1 0)
                *picture-changes* (logand k 1))
          (when (= +gb-color+ 1)
            (color-power-on)
            (picture-reg #xFF4F 0))
          (picture-vram 0)
          (when (= +gb-color+ 1) (picture-vram 1) (picture-reg #xFF4F 0))
          (picture-sprites (random-below 160))
          (picture-palettes)
          (picture-scroll)
          (when (= +gb-color+ 1) (picture-reg #xFF6C (random-bits)))
          (picture-reg #xFF40 (logior #x80 (random-bits))))
  :line ((y)
         (setq *ly* y)
         (when (and (= *picture-off* 1) (= y 100) (lcd-on-p)) (picture-reg #xFF40 (logand *lcdc* #x7F)))
         (when (= *wy* y) (setq *win-y-hit* 1))
         (when (and (= *picture-changes* 0) (lcd-on-p))
           (case (random-below 24)
             (0 (picture-reg #xFF40 (logior #x80 (random-bits))))
             (1 (picture-scroll))
             (2 (picture-palettes))
             (3 (picture-sprites (+ y 16)))
             (4 (when (= +gb-color+ 1) (picture-reg #xFF6C (random-bits))))
             (5 (dotimes (i 40) (gb-write8 (+ #x8000 (random-below #x2000)) (logand (random-bits) 255))))
             (6 (when (= (random-below 40) 0) (picture-reg #xFF40 (logand (random-bits) #x7F))))
             (t nil)))
         (when (lcd-on-p)
           (setq *dma-active* (if (= (random-below 30) 0) 1 0))
           (oam-scan)
           (when (= (random-below 12) 0) (picture-reg #xFF40 (logxor *lcdc* 4)))
           (line-picture)))
  :pixel ((x y) (screen-pixel x y))
  :also (*win-line*))
