;;;; lcd.lisp - the picture of the Game Boy's PPU, and of the Color's.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [PANDOCS "Tile Data", "Tile Maps", "Window", "OAM", "LCDC", "Palettes", "Drawing priority"]. One map of 32 x 32
;;;; cells that scrolls both ways, the window over it, and the 10 objects that the scan picked, the one with the least X
;;;; in front (on the Color, by OAM order). R: 0 LCDC, 1 SCY, 2 SCX, 3 WX, 4 the window's line, 5 1 once WY was
;;;; reached, 6 how many objects, 7 1 in the Color's mode, 8 OPRI, 9 1 on the Color, 10 BGP, 11 OBP0, 12 OBP1,
;;;; 13 1 with the LCD off. OBJS is what the scan picked. Colour numbers: 0-31 the background's (in the Game Boy's mode
;;;; its shade), 32-63 the objects', 64 white, the screen with the LCD off.

(in-package :isa.gbppu)

(deflayers lcd
  "the picture of the Game Boy's PPU: a map of cells, a window over it and 10 objects a line, 4 colours a cell"
  (:size 160 144)
  (:memory vram 16384 8)
  (:chip oam 256 8)
  (:chip objs 10 8)
  (:chip r 16 8)
  (:colours 128)
  (:let (on (= (r 13) 0))
        ;; the window shows on this line
        (win (and (logbitp 5 (r 0)) (or (= (r 7) 1) (logbitp 0 (r 0))) (= (r 5) 1) (<= (r 3) 166))))
  (:cells tile vram (8 8) 2 (+ (* 128 cell) (* 16 row) (* 8 plane) (- 7 column)))
  (:backdrop (if on 0 64))
  (:layer map
    (:when on)
    (:let (inwin (and win (>= (+ x 7) (r 3)))))
    (:at (if inwin (logand (- (+ x 263) (r 3)) 255) (logand (+ x (r 2)) 255))
         (if inwin (r 4) (logand (+ y (r 1)) 255)))
    (:let (place (+ (if (logbitp (if inwin 6 3) (r 0)) #x1C00 #x1800) (* 32 (ash py -3)) (ash px -3)))
          (code (vram place))
          (attr (if (= (r 7) 1) (vram (+ #x2000 place)) 0)))
    ;; LCDC bit 4 clear: the numbers count from #x9000, the upper half down
    (:cell tile (+ (if (or (logbitp 4 (r 0)) (>= code 128)) code (+ code 256)) (if (logbitp 3 attr) 512 0))
           :flip-x (logbitp 5 attr) :flip-y (logbitp 6 attr))
    (:shows t)
    (:colour (if (= (r 7) 1)
                 (+ (* 4 (logand attr 7)) dot)
                 (if (logbitp 0 (r 0)) (logand (ash (r 10) (- (* 2 dot))) 3) 0)))
    ;; behind the objects: colour 0, and LCDC bit 0 clear. In front of all: the Color's bit 7 of the map
    (:rank (if (or (not (logbitp 0 (r 0))) (= dot 0)) 5 (if (logbitp 7 attr) 1 3))))
  (:sprites object (n 10)
    (:when (and on (logbitp 1 (r 0))))
    (:let (at (* 4 (logand (objs n) 63)))
          (tall (if (logbitp 2 (r 0)) 16 8))
          (top (oam at))
          (edge (oam (+ at 1)))
          (code (oam (+ at 2)))
          (attr (oam (+ at 3))))
    (:end (>= n (r 6)))
    (:size 8 tall)
    (:row (logand (- (+ y 16) top) (- tall 1)))
    (:most 10)
    (:order (if (and (= (r 9) 1) (= (r 8) 0)) 0 edge))
    (:left (- edge 8))
    (:cell tile (+ (if (and (= (r 7) 1) (logbitp 3 attr)) 512 0) (if (= tall 16) (logior (logand code #xFE) (ash row -3)) code))
           :flip-x (logbitp 5 attr) :flip-y (logbitp 6 attr))
    (:colour (+ 32 (if (= (r 7) 1)
                       (+ (* 4 (logand attr 7)) dot)
                       (+ (if (logbitp 4 attr) 4 0) (logand (ash (if (logbitp 4 attr) (r 12) (r 11)) (- (* 2 dot))) 3)))))
    (:rank (if (logbitp 7 attr) 4 2))))
