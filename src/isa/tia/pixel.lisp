;;;; pixel.lisp - the picture of the TIA: its playfield, what lies in front, and what meets.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The chip has no memory of a picture. Its objects - two players, two missiles, a ball - are counters that run with the
;;;; beam, and at each dot each one is there or not: that is the machine's (src/sys/a2600/tia.lisp), and the :BEAM here. What a
;;;; dot shows of them, of the playfield and of the four colours, is this. The program writes the registers while the line is
;;;; drawn.
;;;;
;;;; [SPG] is the console's programming guide, [2K6SPECS] a text of its registers; the machine's README has the sources.

(in-package :isa.tia)

(deflayers picture
  "the picture of the TIA: a playfield of 40 cells, two players, two missiles and a ball, four colours of 128"
  (:size 160 264)
  (:beam 32 (p0 1) (p1 1) (m0 1) (m1 1) (bl 1) (dark 1))       ; DARK: horizontal blank, the comb and the dots after a RSYNC
  (:chip r 45 8)                        ; the write registers
  (:chip latch 3 8)                     ; PF0 to PF2 as the playfield's serialiser took them
  (:colours 128)                        ; a colour register's bits 1 to 7
  (:let (blank (logbitp 1 (r 1))) (over (logbitp 2 (r #x0A))) (score (logbitp 1 (r #x0A))) (mirror (logbitp 0 (r #x0A)))
        (first-colour (ash (r 6) -1)) (second-colour (ash (r 7) -1)) (field-colour (ash (r 8) -1))
        ;; 20 cells of four dots; the right half has them again, or their mirror [SPG 5.0]
        (right (>= x 80))
        (cell (if right (if mirror (- 39 (ash x -2)) (- (ash x -2) 20)) (ash x -2)))
        ;; PF0 from D4 up, PF1 from D7 down, PF2 from D0 up
        (cells (logior (latch 0) (ash (latch 1) 8) (ash (latch 2) 16)))
        (pf (and (= dark 0) (logbitp (logand (if (and (>= cell 4) (< cell 12)) (- 19 cell) (+ cell 4)) 31) cells))))
  (:backdrop (ash (r 9) -1))
  (:layer nothing (:shows (or blank (= dark 1))) (:colour 0) (:rank 0))
  (:layer first (:shows (or (= p0 1) (= m0 1))) (:colour first-colour) (:rank 3))
  (:layer second (:shows (or (= p1 1) (= m1 1))) (:colour second-colour) (:rank 4))
  ;; CTRLPF D2 puts the playfield and the ball before the players [SPG TIA 1A 9B]
  (:layer ball (:shows (= bl 1)) (:colour field-colour) (:rank (if over 2 5)))
  (:layer playfield
    (:shows pf)
    (:colour (if score (if right second-colour first-colour) field-colour))  ; D1: each half in its player's colour
    (:rank (if over 1 6)))
  ;; the collision registers $00 to $07, D7 and D6 of each [2K6SPECS]
  (:pairs collision (not blank)
    (m0 p1) (m0 p0)  (m1 p0) (m1 p1)  (p0 pf) (p0 bl)  (p1 pf) (p1 bl)
    (m0 pf) (m0 bl)  (m1 pf) (m1 bl)  (bl pf) nil      (p0 p1) (m0 m1)))
