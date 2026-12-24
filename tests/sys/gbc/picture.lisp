;;;; picture.lisp - random states of the Game Boy Color's picture (tests/grv/picstates.lisp), written through the bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;; given: (= +gb-color+ 1): the model's constant, 1 on the Color
;; given: (= +gb-color+ 0): the model's constant, 1 here; the Game Boy's own branch is the gb sweep's
;; given: (/= oc 0): inside the Game Boy's branch, which the gb sweep runs
;; given: (logbitp 7 oa): the same branch
;; given: (= bgc 0): the same branch
;; given: (logbitp 4 oa): the same branch
;; given: *lcdc* 80: a line is drawn with the LCD on (PPU-DOT, PPU-TICK)
;; given: *cgb* FE: 0 or 1 (main.lisp's load sets it so)
;; given: *win-y-hit* FE: PPU-DOT sets it to 1 and clears it
;; given: *nobj* F0: OAM-SCAN stops at 10
;; given: *objs* C0: OAM-SCAN puts numbers below 40
;; given: *opri* FE: FF6C keeps one bit (color.lisp)
;; given: *obj-pal*: PAL-COLOUR reads it through its argument; the states write it by FF6B
;; given: *bg-pal*: PAL-COLOUR reads it through its argument; the states write it by FF69
;; equal: 0 as 1 in (win (and (logbitp 5: LCDC bit 0 is read only in the compatibility mode, and clear it gives colour 0, window or not
;; equal: 3 as 4 in (win (and (logbitp 5: the window's line (R 4) is at most 143, so the window is on when WX is past 166, where no dot shows it
;; equal: 166 as 167 in (win (and (logbitp 5: a WX past 166 puts the window right of dot 159
;; equal: 0 as 1 in (:backdrop (if on: with the LCD on the map covers every dot, and the backdrop is not seen
;; equal: 64 as 65 in (:backdrop (if on: colour-rgb gives white for every number from 64
;; equal: 0 as 1 in (attr (if (= (r 7): in the compatibility mode ATTR 1 reads as 0: no rule of that mode reads bit 0
;; equal: 10 as 11 in (:most 10): OAM-SCAN picks 10 at most (the given *nobj*)
;; equal: 0 as 1 in (:order (if (and: by OAM order every object gets the one key, and ties go by number
;; equal: 4 as 5 in (+ (if (logbitp 4 attr) 4 0): a bit of ATTR picks OBP0 or OBP1's colours in the compatibility mode, whose two palettes hold the same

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
  (picture-reg #xFF4B (random-of (random-below 8) (random-near 7) (random-near 166) 166 (+ 64 (random-below 64)) (random-bits)))
  nil)

(defvar *picture-changes* 0)
(defvar *picture-off* 0 "1: the LCD is turned off in the middle of this picture")

(define-picture-states gbc-picture
  :size (160 144) :states 24
  :state ((k)
          (setq *cgb* (if (and (= +gb-color+ 1) (/= (logand k 3) 3) (/= (logand k 7) 2)) 1 0) *dma-active* 0 *ppu-mode* 0 *lcdc* 0 *win-line* 0 *win-y-hit* 0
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
