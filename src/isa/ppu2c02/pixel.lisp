;;;; pixel.lisp - the picture of the 2C02: what a dot shows of the background's and the sprite's bits, and sprite 0 hit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The chip has no memory of a picture: its fetches, shifters and sprite units run with the dot, and at each one give a
;;;; background pixel and a sprite's (the :BEAM; src/sys/nes/render.lisp). What a dot shows of them, of the palette and of
;;;; PPUMASK is this [NESDEV "PPU rendering", "PPU sprite priority", "PPU palettes", "Colour emphasis"]. The program writes
;;;; the palette and PPUMASK while the line is drawn.

(in-package :isa.ppu2c02)

(deflayers picture
  "the picture of the 2C02: a background and a sprite of 2 bits each over a palette of 32, 6 bits and 3 of emphasis"
  (:size 256 240)
  ;; BG and SP: the pixels' 2 bits, BGPAL and SPPAL their palettes; FRONT: the sprite's priority bit is clear; S0: it is
  ;; sprite 0; BACK: the palette entry behind all, 0 but where the chip is in forced blank and its address is in the palette
  (:beam 32 (bg 3) (bgpal 3) (sp 3) (sppal 3) (front 1) (s0 1) (back 31))
  (:chip pal 32 8 :dot)                 ; the palette
  (:chip r 2 8)                         ; 0: PPUMASK; 1: the emphasis bits as the screen keeps them
  (:colours 512)                        ; a palette entry's 6 bits, the emphasis above them
  (:let (grey (logbitp 0 (r 0)))
        (opaque-bg (and (/= bg 0) (logbitp 3 (r 0)) (or (>= x 8) (logbitp 1 (r 0)))))
        (opaque-sp (and (/= sp 0) (logbitp 4 (r 0)) (or (>= x 8) (logbitp 2 (r 0))))))
  (:backdrop 0)
  (:layer behind (:colour (pal back)) (:rank 3))
  (:layer background (:shows opaque-bg) (:colour (pal (logior (ash bgpal 2) bg))) (:rank 1))
  (:layer sprite (:shows opaque-sp) (:colour (pal (logior 16 (ash sppal 2) sp))) (:rank (if (= front 1) 0 2)))
  ;; sprite 0 hit: not at the line's last dot
  (:pairs hit (and (/= x 255) (= s0 1)) (opaque-sp opaque-bg))
  (:mix (logior (logand number (if grey #x30 #x3F)) (ash (logand (r 1) 7) 6))))
