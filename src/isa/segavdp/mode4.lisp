;;;; mode4.lisp - the picture of the 315-5124 in its mode 4.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One map of 32 x 28 cells that scrolls both ways, 64 sprites of which 8 share a line, and 32 colours: the map takes
;;;; either half, the sprites the upper one. A cell of the map may lie in front of the sprites, where its dot is not 0. The
;;;; scroll stays off the first two rows of cells (R0 bit 6) or the last eight columns (R0 bit 7), for a panel there.

(in-package :isa.segavdp)

(deflayers mode4
  "the picture of the 315-5124 in mode 4: a map of cells and 64 sprites, 16 colours a cell out of 32"
  (:size 256 192)
  (:memory vram 16384 8)
  (:chip r 16 8)
  (:colours 32)
  (:let (on (logbitp 6 (r 1))) (ground (+ 16 (logand (r 7) 15))))
  (:cells tile vram (8 8) 4 (+ (* 256 cell) (* 32 row) (* 8 plane) (- 7 column)))
  (:backdrop ground)
  (:layer map
    (:when on)
    (:let (across (if (and (logbitp 6 (r 0)) (< y 16)) 0 (r 8)))
          (down (if (and (logbitp 7 (r 0)) (>= x 192)) 0 (r 9))))
    (:at (logand (- x across) 255) (mod (+ y down) 224))
    (:let (name (+ (ash (logand (r 2) #x0E) 10) (* 64 (ash py -3)) (* 2 (ash px -3))))
          (entry (logior (vram name) (ash (vram (+ name 1)) 8))))
    (:cell tile (bit-field entry 0 9) :flip-x (logbitp 9 entry) :flip-y (logbitp 10 entry))
    (:shows t)
    (:colour (+ dot (if (logbitp 11 entry) 16 0)))
    (:rank (if (and (logbitp 12 entry) (/= dot 0)) 1 3)))
  (:sprites sprite (n 64)               ; "a lower-entry sprite is displayed over" a higher one [MSVDP]
    (:when on)
    (:let (table (ash (logand (r 5) #x7E) 7)) (tall (logbitp 1 (r 1))) (top (vram (+ table n))))
    (:end (= top #xD0))
    (:size 8 (if tall 16 8))
    (:row (- y (logand (+ top 1) 255)))
    (:most 8 overflow)
    (:left (vram (+ table 128 (* 2 n))))
    (:let (pattern (vram (+ table 129 (* 2 n)))))
    (:cell tile (+ (if (logbitp 2 (r 6)) 256 0) (if tall (logand pattern #xFE) pattern) (ash row -3)))
    (:colour (+ 16 dot))
    (:rank 2))
  (:layer edge
    (:when (and on (logbitp 5 (r 0))))
    (:shows (< x 8))
    (:colour ground)
    (:rank 0)))
