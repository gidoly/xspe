;;;; screen.lisp - what a control byte of Varvara's Screen draws: a rectangle or a sprite of 8 x 8, as instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [VARVARA] "Screen", in [UXN11]'s terms where the page is silent. A layer's byte holds the background's colour in bits
;;;; 0-1 and the foreground's in bits 2-3. A DEO to port #x2e (the pixel) or #x2f (the sprite) draws by its control byte,
;;;; and the byte is the instruction's word: its bits choose the instruction and are its fields. Two programs run:
;;;;
;;;;   SETUP   what is worked out once for a DEO and for each sprite and row of it: a word is a stage's number above the
;;;;           control byte
;;;;   PAINT   once a pixel: the layer's byte in DST, KEEP 1 where it is stored back; a word is the port (0 pixel, 1
;;;;           sprite) above the control byte
;;;;
;;;; The loops over the pixels and the memories (the layers, the sprite's bytes in RAM) are the machine's.

(in-package :isa.uxnscreen)

(defstruct (screen (:conc-name screen-))
  ;; a pixel
  (dst 0 :type u32) (keep 0 :type u32) (ch1 0 :type u32) (ch2 0 :type u32) (col 0 :type u32)
  ;; the device's registers: X and Y, the sprite's address, the screen's size, the auto byte's moves
  (x 0 :type u32) (y 0 :type u32) (addr 0 :type u32) (w 0 :type u32) (h 0 :type u32)
  (auto-x 0 :type u32) (auto-y 0 :type u32) (dx 0 :type u32) (dy 0 :type u32) (da 0 :type u32)
  ;; the sprite that is drawn, its row, where its bytes are
  (sx 0 :type u32) (sy 0 :type u32) (row 0 :type u32) (src 0 :type u32)
  ;; a rectangle, in the layers' own coordinates
  (left 0 :type u32) (top 0 :type u32) (wide 0 :type u32) (high 0 :type u32))

(defregs screen
  (dst :width 8 :slot screen-dst) (keep :width 1 :slot screen-keep)
  (ch1 :width 8 :slot screen-ch1) (ch2 :width 8 :slot screen-ch2) (col :width 3 :slot screen-col)
  (x :width 32 :slot screen-x) (y :width 32 :slot screen-y) (addr :width 16 :slot screen-addr)
  (w :width 16 :slot screen-w) (h :width 16 :slot screen-h)
  (auto-x :width 1 :slot screen-auto-x) (auto-y :width 1 :slot screen-auto-y)
  (dx :width 8 :slot screen-dx) (dy :width 8 :slot screen-dy) (da :width 8 :slot screen-da)
  (sx :width 32 :slot screen-sx) (sy :width 32 :slot screen-sy) (row :width 3 :slot screen-row) (src :width 32 :slot screen-src)
  (left :width 32 :slot screen-left) (top :width 32 :slot screen-top) (wide :width 32 :slot screen-wide) (high :width 32 :slot screen-high))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +setup-rect+ 0) (defconstant +setup-after+ 1) (defconstant +setup-place+ 2) (defconstant +setup-row+ 3)
  (defconstant +setup-next+ 4) (defconstant +setup-done+ 5)
  (defconstant +paint-pixel+ 0) (defconstant +paint-sprite+ 1))

(defisa setup :width 11 :state screen :doc "what a DEO works out before its pixels: a stage, then the control byte")
(defisa paint :width 9 :state screen :doc "a pixel: the port, then the control byte")

(defmacro signed (file) `(sext 32 (reg ,file)))
(defmacro add (file n) `(set-reg ,file (wrap 32 (+ (reg ,file) ,n))))

;;; ---- the pixel port: a pixel, or a rectangle to the screen's edges ---------------------------------

(definsn setup rect-one "000 0 - ------"
  (:doc "the pixel at X, Y, those below 0 at 0; none past the edges")
  (let* ((x1 (max (signed x) 0)) (y1 (max (signed y) 0)) (on (and (< x1 (reg w)) (< y1 (reg h)))))
    (declare (type s32 x1 y1))
    (set-reg keep (if on 1 0))
    (set-reg left (wrap 32 (+ x1 8))) (set-reg top (wrap 32 (+ y1 8))) (set-reg wide 1) (set-reg high 1)))

(definsn setup rect-fill "000 1 - fy:1 fx:1 ----"
  (:doc "a fill from X, Y to the edges, or from the edges to X, Y where flipped")
  (let* ((x (max (signed x) 0)) (y (max (signed y) 0)) (on (and (< x (reg w)) (< y (reg h))))
         (x1 (if (= fx 1) 8 (+ x 8))) (x2 (if (= fx 1) x (reg w)))
         (y1 (if (= fy 1) 8 (+ y 8))) (y2 (if (= fy 1) y (reg h))))
    (declare (type s32 x y x1 x2 y1 y2))
    (set-reg keep (if on 1 0))
    (set-reg left (wrap 32 x1)) (set-reg top (wrap 32 y1))
    (set-reg wide (wrap 32 (- (+ x2 8) x1))) (set-reg high (wrap 32 (- (+ y2 8) y1)))))

(definsn setup after-one "001 0 - fy:1 fx:1 ----"
  (:doc "auto X and Y move by one, backwards where flipped")
  (progn
    (add x (if (= (reg auto-x) 1) (if (= fx 1) -1 1) 0))
    (add y (if (= (reg auto-y) 1) (if (= fy 1) -1 1) 0))))

(definsn setup after-fill "001 1 - ------"
  (:doc "a fill moves nothing")
  nil)

(definsn paint paint-background "0 - 0 - - - - c:2"
  (:doc "the background's colour of the layer byte")
  (progn (set-reg dst (logior (logand (reg dst) 12) c)) (set-reg keep 1)))

(definsn paint paint-foreground "0 - 1 - - - - c:2"
  (:doc "the foreground's")
  (progn (set-reg dst (logior (logand (reg dst) 3) (ash c 2))) (set-reg keep 1)))

;;; ---- the sprite port: 8 x 8 dots, 1 or 2 bits each, RML + 1 of them --------------------------------

(definsn setup place "010 - - ------"
  (:doc "the sprite is on the layers, with the margin of 8 dots around the screen")
  (let* ((x (signed sx)) (y (signed sy)))
    (declare (type s32 x y))
    (set-reg keep (if (or (< x -8) (< y -8) (> x (reg w)) (> y (reg h))) 0 1))))

(definsn setup row "011 - - fy:1 - ----"
  (:doc "the bytes of the sprite's row ROW: from the last one down where flipped")
  (set-reg src (wrap 32 (+ (reg addr) (if (= fy 1) (- 7 (reg row)) (reg row))))))

(definsn setup next "100 wide:1 - fy:1 fx:1 ----"
  (:doc "the next sprite of the same DEO: with auto X they go down, with auto Y to the right; 2 bits a dot take twice the bytes")
  (progn
    (add sx (if (= fx 1) (- (reg dy)) (reg dy)))
    (add sy (if (= fy 1) (- (reg dx)) (reg dx)))
    (set-reg addr (wrap 16 (+ (reg addr) (ash (reg da) wide))))))

(definsn setup done "101 - - fy:1 fx:1 ----"
  (:doc "after the DEO: auto X moves 8 dots, auto Y too, backwards where flipped")
  (progn
    (add x (if (= (reg auto-x) 1) (if (= fx 1) (- (reg dx)) (reg dx)) 0))
    (add y (if (= (reg auto-y) 1) (if (= fy 1) (- (reg dy)) (reg dy)) 0))))

(defmacro sprite-pixel (mask shift)
  "the dot COL of the row: its value C from the two planes, its colour from BLEND; the blends divisible by 5 let the dots
   of value 0 through. MASK keeps the other layer, SHIFT puts the colour into its own"
  `(let* ((bit (if (= fx 1) (reg col) (- 7 (reg col))))
          (c (logior (logand (ash (reg ch1) (- bit)) 1) (ash (logand (ash (reg ch2) (- bit)) 1) 1)))
          (k (logand blend 3))
          ;; [UXN11] blend_lut: value 0 takes BLEND / 4; the others turn through the colours 1 to 3, at K = 0 as they are less 1
          (v (cond ((= c 0) (ash blend -2))
                   ((= k 0) (- c 1))
                   (t (+ 1 (mod (+ c k 1) 3))))))
     (set-reg keep (if (or (/= (mod blend 5) 0) (/= c 0)) 1 0))
     (set-reg dst (logior (logand (reg dst) ,mask) (ash v ,shift)))))

(definsn paint sprite-background "1 - 0 - fx:1 blend:4"
  (:doc "a sprite's dot into the background")
  (sprite-pixel 12 0))

(definsn paint sprite-foreground "1 - 1 - fx:1 blend:4"
  (:doc "into the foreground")
  (sprite-pixel 3 2))

(define-executor setup-step setup)
(define-executor paint-step paint)
