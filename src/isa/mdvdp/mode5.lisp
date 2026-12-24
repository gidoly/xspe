;;;; mode5.lisp - the picture of the Mega Drive's VDP (the 315-5313) in mode 5.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [MDVDP "Patterns", "Name tables", "Scrolling", "Window", "Sprites", "Priority", "Shadow/highlight"]; [GENSOFT "VDP"].
;;;; Two planes of cells that scroll, a window over plane A, and sprites in a linked list. R is the VDP's registers.
;;;; Colour numbers are a CRAM index (a palette and a colour, 0-63) plus 64 times the shade: 0 normal, 1 shadow,
;;;; 2 highlight. Front to back: sprites high (rank 1), A high, B high, sprites low, A low, B low, the backdrop.

(in-package :isa.mdvdp)

(deflayers mode5
  "the picture of a VDP in mode 5: two planes, a window and linked sprites, 4 palettes of 16 colours, shadow and highlight"
  (:size 320 240)
  (:memory vram 65536 8)
  (:memory vsram 64 16)          ; 40 words of it are written
  (:chip r 24 8)
  (:colours 256)              ; 64 entries at 3 shades; the rest is not used
  (:let (h40 (logbitp 0 (r 12)))
        (limit (if h40 320 256))
        (on (and (logbitp 6 (r 1)) (logbitp 2 (r 1))))
        ;; register 16's sizes in cells; the value 2 is not valid and is 32
        (pw (case (logand (r 16) 3) (1 64) (3 128) (t 32)))
        (ph (case (logand (ash (r 16) -4) 3) (1 64) (3 128) (t 32)))
        ;; register 11's horizontal scroll: the line whose words are read
        (scrolled (case (logand (r 11) 3) (0 0) (1 (logand y 7)) (2 (logand y #xFFF8)) (t y)))
        (table (ash (logand (r 13) #x3F) 10)))
  (:cells tile vram (8 8) 4 (+ (* 256 cell) (* 32 row) (* 8 (ash column -1)) (* 4 (- 1 (logand column 1))) plane))
  (:backdrop (logand (r 7) #x3F))
  (:layer b
    (:let (base (ash (logand (r 4) 7) 13))
          (hs (logand (logior (ash (vram (+ table (* 4 scrolled) 2)) 8) (vram (+ table (* 4 scrolled) 3))) #x3FF))
          (vs (logand (vsram (if (logbitp 2 (r 11)) (+ (* 2 (ash x -4)) 1) 1)) #x3FF)))
    (:at (logand (- (+ x 1024) hs) (- (* pw 8) 1)) (logand (+ y vs) (- (* ph 8) 1)))
    (:let (place (+ base (* 2 (+ (* (ash py -3) pw) (ash px -3)))))
          (entry (logior (ash (vram place) 8) (vram (+ place 1)))))
    (:cell tile (logand entry #x7FF) :flip-x (logbitp 11 entry) :flip-y (logbitp 12 entry))
    (:shows (and on (/= dot 0)))
    (:colour (+ (* 16 (logand (ash entry -13) 3)) dot))
    (:rank (if (logbitp 15 entry) 3 6))
    (:value bp 1 (ash entry -15))
    ;; what the mix needs that is no part's: they count at every dot
    (:value back 63 (logand (r 7) #x3F))
    (:value plain 1 (if (or (not on) (and (logbitp 5 (r 0)) (< x 8))) 1 0))
    (:value marked 1 (if (logbitp 3 (r 12)) 1 0)))
  (:layer a
    ;; the window is where register 18's rows or register 17's columns say; it does not scroll
    (:let (rows (* (logand (r 18) #x1F) 8))
          (cols (* (logand (r 17) #x1F) 16))
          (inwin (or (if (logbitp 7 (r 18)) (>= y rows) (< y rows))
                     (if (logbitp 7 (r 17)) (>= x cols) (< x cols))))
          (base (if inwin (ash (logand (r 3) (if h40 #x3C #x3E)) 10) (ash (logand (r 2) #x38) 10)))
          (row-cells (if inwin (if h40 64 32) pw))
          (hs (logand (logior (ash (vram (+ table (* 4 scrolled))) 8) (vram (+ table (* 4 scrolled) 1))) #x3FF))
          (vs (logand (vsram (if (logbitp 2 (r 11)) (* 2 (ash x -4)) 0)) #x3FF)))
    (:at (if inwin x (logand (- (+ x 1024) hs) (- (* pw 8) 1))) (if inwin y (logand (+ y vs) (- (* ph 8) 1))))
    (:let (place (+ base (* 2 (+ (* (ash py -3) row-cells) (ash px -3)))))
          (entry (logior (ash (vram place) 8) (vram (+ place 1)))))
    (:cell tile (logand entry #x7FF) :flip-x (logbitp 11 entry) :flip-y (logbitp 12 entry))
    (:shows (and on (/= dot 0)))
    (:colour (+ (* 16 (logand (ash entry -13) 3)) dot))
    (:rank (if (logbitp 15 entry) 2 5))
    (:value ap 1 (ash entry -15)))
  (:sprites sprite (n 128)
    (:when on)
    ;; the table's 8 bytes of a sprite: Y, size and link, name table entry, X
    (:let (e (+ (ash (logand (r 5) (if h40 #x7E #x7F)) 9) (* n 8)))
          (top (logand (logior (ash (vram e) 8) (vram (+ e 1))) #x3FF))
          (size (vram (+ e 2)))
          (link (logand (vram (+ e 3)) #x7F))
          (attr (logior (ash (vram (+ e 4)) 8) (vram (+ e 5))))
          (xf (logand (logior (ash (vram (+ e 6)) 8) (vram (+ e 7))) #x1FF))
          (wc (+ (logand (ash size -2) 3) 1))
          (hc (+ (logand size 3) 1)))
    ;; 80 sprites are walked in H40, 64 in H32
    (:next link (if h40 80 64))
    (:size (* 8 wc) (* 8 hc))
    (:row (- (+ y 128) top))
    ;; 20 sprites a line, 16 in H32, and as many dots as the line is wide
    (:most 20 overflow)
    (:carry count 20 (min 20 (+ count 1)))
    (:tell overflow (and (not h40) (>= count 16)))
    ;; a sprite at X 0 after one at another X hides itself and the line's later ones
    (:carry seen 1 (if (/= xf 0) 1 seen))
    (:let (gone (and (= xf 0) (= seen 1))))
    (:carry hidden 1 (if gone 1 hidden))
    (:carry dots 320 (min 320 (+ dots (* 8 wc))))
    (:tell overflow (> (+ dots (* 8 wc)) limit))
    (:left (- xf 128))
    (:cell tile (logand (+ (logand attr #x7FF) (* (ash column -3) hc) (ash row -3)) #x7FF)
           :flip-x (logbitp 11 attr) :flip-y (logbitp 12 attr))
    (:let (colour (+ (* 16 (logand (ash attr -13) 3)) dot))
          (dx (+ (- xf 128) across)))
    (:shows (and (/= dot 0)
                 (< count (if h40 20 16)) (= hidden 0) (not gone)
                 (< across (- limit dots))
                 (< dx limit)))
    (:meet collision)
    (:colour colour)
    (:rank (if (logbitp 15 attr) 1 4))
    ;; with shadow and highlight on, palette 3's colours 14 and 15 are not drawn: they change what is behind them
    (:drawn (not (and (logbitp 3 (r 12)) (or (= colour 62) (= colour 63)))))
    (:value kind 3 (case colour (62 1) (63 2) (t 3)))
    (:value high 1 (ash attr -15)))
  (:mix (if (= plain 1)
            back
            (+ (logand number 63)
               (* 64 (cond ((= marked 0) 0)
                           ((and (= kind 1) (or (= high 1) (and (/= rank 2) (/= rank 3)))) (if (or (= ap 1) (= bp 1)) 2 0))
                           ((and (= kind 2) (or (= high 1) (and (/= rank 2) (/= rank 3)))) 1)
                           ((or (= rank 1) (and (= rank 4) (= (logand number 15) 14))) 0)
                           ((or (= ap 1) (= bp 1)) 0)
                           (t 1)))))))
