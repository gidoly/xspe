;;;; pixel.lisp - the picture of the TMS9918A.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 256 x 192 dots out of 16 KiB of the chip's own memory. The mode bits M1 to M3 choose the background, over which lie 32
;;;; sprites, four on a line, the first one uppermost. Colour 0 lets the next thing be seen: another sprite, the background, the
;;;; backdrop.
;;;;
;;;; [TMS9918A-DM] has the four modes and the sprites, [TMS9918A-SY] what the chip makes of two or three mode bits together:
;;;; with M3, text and multicolour have a pattern table for each third of the screen, as graphics II has; with M1 and M2
;;;; the memory is not read at all, and no mode with M1 has sprites.

(in-package :isa.tms9918a)

(deflayers picture
  "the picture of the TMS9918A: four modes and what their bits make together, 32 sprites, 16 colours"
  (:size 256 192)
  (:memory vram 16384 8)
  (:chip r 8 8)
  (:colours 16)
  (:let (on (logbitp 6 (r 1))) (m1 (logbitp 4 (r 1))) (m2 (logbitp 3 (r 1))) (m3 (logbitp 1 (r 0)))
        (ground (logand (r 7) 15)) (ink (ash (r 7) -4))
        (names (ash (logand (r 2) 15) 10))
        ;; with M3 each third of the screen has patterns of its own, as far as R4's other two bits let it
        (third (if m3 (ash (ash y -6) 8) 0)) (mask (logior (ash (logand (r 4) 3) 8) 255))
        (patterns (ash (logand (r 4) (if m3 4 7)) 11)))
  (:backdrop ground)
  (:layer graphics
    (:when (and on (not m1) (not m2)))
    (:let (name (logior third (vram (+ names (* 32 (ash y -3)) (ash x -3)))))
          (dots (vram (+ patterns (* 8 (logand name mask)) (logand y 7))))
          ;; graphics II has two colours for each row of a pattern, graphics I for eight patterns
          (pair (vram (if m3
                          (+ (ash (logand (r 3) #x80) 6) (* 8 (logand name (logior (ash (logand (r 3) #x7F) 3) 7))) (logand y 7))
                          (+ (ash (r 3) 6) (ash name -3)))))
          (paint (if (logbitp (- 7 (logand x 7)) dots) (ash pair -4) (logand pair 15))))
    (:shows (/= paint 0)) (:colour paint) (:rank 2))
  (:layer multicolour                   ; a pattern's byte is the colours of two blocks of 4 x 4 dots
    (:when (and on m2 (not m1)))
    (:let (name (logior third (vram (+ names (* 32 (ash y -3)) (ash x -3)))))
          (pair (vram (+ patterns (* 8 (logand name mask)) (logand (ash y -2) 7))))
          (paint (if (logbitp 2 x) (logand pair 15) (ash pair -4))))
    (:shows (/= paint 0)) (:colour paint) (:rank 2))
  (:layer text                          ; 40 names a row of 6 dots each, 8 dots of backdrop at each side
    (:when (and on m1 (not m2)))
    (:let (inside (and (>= x 8) (< x 248))) (across (if inside (- x 8) 0))
          (name (logior third (vram (+ names (* 40 (ash y -3)) (floor across 6)))))
          (dots (vram (+ patterns (* 8 (logand name mask)) (logand y 7)))))
    (:shows (and inside (/= ink 0) (logbitp (- 7 (mod across 6)) dots))) (:colour ink) (:rank 2))
  (:layer bars                          ; 4 dots of text's colour and 2 of backdrop, whatever the memory has
    (:when (and on m1 m2))
    (:shows (and (>= x 8) (< x 248) (/= ink 0) (< (mod (- (max x 8) 8) 6) 4))) (:colour ink) (:rank 2))
  (:sprites sprite (n 32)
    (:when (and on (not m1)))
    (:let (large (logbitp 1 (r 1))) (twice (logand (r 1) 1)) (size (ash (if large 16 8) twice))
          (entry (+ (ash (logand (r 5) #x7F) 7) (* 4 n))) (top (vram entry)))
    (:end (= top #xD0))
    (:size size size)
    (:row (- y (if (>= top #xE0) (- top 255) (+ top 1))))
    (:most 4 fifth)
    (:let (shape (vram (+ entry 2))) (attributes (vram (+ entry 3))))
    (:left (- (vram (+ entry 1)) (if (logbitp 7 attributes) 32 0)))
    (:let (at (+ (ash (logand (r 6) 7) 11) (* 8 (if large (logand shape #xFC) shape)) (ash row (- twice))))
          (bits (logior (ash (vram at) 8) (if large (vram (+ at 16)) 0)))
          (paint (logand attributes 15)))
    (:dot (if (logbitp (- 15 (logand (ash across (- twice)) 15)) bits) 1 0))
    (:shows (and (= dot 1) (/= paint 0)))
    (:meet collision (= dot 1))         ; one of colour 0 meets another too
    (:colour paint)
    (:rank 1)))
