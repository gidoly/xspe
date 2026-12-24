;;;; actions.lisp - what a dot of the 2C02's picture does, one instruction each (schedule.lisp says at which dots).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [NESDEV] "PPU rendering", "PPU sprite evaluation", "PPU scrolling", "PPU OAM", "PPU sprite priority".  A word is
;;;; an action's number (5 bits) above a field (3 bits); 0 is no action.

(in-package :isa.ppu2c02)

(defisa dot :width 8 :state chip :doc "an action of a dot: its number, then a field")

;;; ---- the scroll ("PPU scrolling") -------------------------------------------------------------------------

(defun inc-coarse-x ()
  (if (= (logand *v* #x1F) 31)
      (setq *v* (logxor (logand *v* #x7FE0) #x0400))
      (setq *v* (+ *v* 1)))
  nil)

(defun inc-y ()
  (if (/= (logand *v* #x7000) #x7000)
      (setq *v* (+ *v* #x1000))
      (let ((y (logand (ash *v* -5) 31)))
        (declare (type u16 y))
        (setq *v* (logand *v* #x0FFF))
        (cond ((= y 29) (setq *v* (logxor (logand *v* #x7C1F) #x0800)))
              ((= y 31) (setq *v* (logand *v* #x7C1F)))
              (t (setq *v* (logior (logand *v* #x7C1F) (ash (+ y 1) 5)))))))
  nil)

(definsn dot coarse-x "00001 ---" (inc-coarse-x))
(definsn dot fine-y "00010 ---" (inc-y))
(definsn dot copy-x "00011 ---" (set-reg v (logior (logand (reg v) #x7BE0) (logand (reg tv-addr) #x041F))))
(definsn dot copy-y "00100 ---" (set-reg v (logior (logand (reg v) #x041F) (logand (reg tv-addr) #x7BE0))))

;;; ---- the background ---------------------------------------------------------------------------------------

(defmacro pattern-table ()
  "where the background's tiles' patterns begin"
  '(if (logbitp 4 (reg ctrl)) #x1000 0))

(definsn dot shift "00101 ---"
  (:doc "the shifters' serial inputs: 0 into the low plane, 1 into the high one, the attribute latch's bits into the
attribute's [ACCURACYCOIN \"BG Serial In\"]")
  (progn
    (set-reg bg-lo (logand (ash (reg bg-lo) 1) #xFFFF))
    (set-reg bg-hi (logand (logior (ash (reg bg-hi) 1) 1) #xFFFF))
    (set-reg at-lo (logand (logior (ash (reg at-lo) 1) (logand (reg at-latch) 1)) #xFFFF))
    (set-reg at-hi (logand (logior (ash (reg at-hi) 1) (ash (reg at-latch) -1)) #xFFFF))))

(definsn dot reload "00110 ---"
  (:doc "the next tile into the shifters' low bytes")
  (progn
    (set-reg bg-lo (logior (logand (reg bg-lo) #xFF00) (reg pt-lo)))
    (set-reg bg-hi (logior (logand (reg bg-hi) #xFF00) (reg pt-hi)))
    (set-reg at-lo (logior (logand (reg at-lo) #xFF00) (if (logbitp 0 (reg at-byte)) #xFF 0)))
    (set-reg at-hi (logior (logand (reg at-hi) #xFF00) (if (logbitp 1 (reg at-byte)) #xFF 0)))
    (set-reg at-latch (logand (reg at-byte) 3))))

(definsn dot name-byte "00111 ---"
  (set-reg nt-byte (chip-read (logior #x2000 (logand (reg v) #x0FFF)))))

(definsn dot attribute-byte "01000 ---"
  (let ((a (chip-read (logior #x23C0 (logand (reg v) #x0C00) (logand (ash (reg v) -4) #x38)
                              (logand (ash (reg v) -2) #x07)))))
    (declare (type u8 a))
    (set-reg at-byte (logand (ash a (- (logior (if (logbitp 6 (reg v)) 4 0) (if (logbitp 1 (reg v)) 2 0)))) 3))))

(definsn dot pattern-low "01001 ---"
  (set-reg pt-lo (chip-read (+ (pattern-table) (* (reg nt-byte) 16) (ash (reg v) -12)))))

(definsn dot pattern-high "01010 ---"
  (set-reg pt-hi (chip-read (+ (pattern-table) (* (reg nt-byte) 16) (ash (reg v) -12) 8))))

(definsn dot pattern-on-bus "01011 ---"
  (:doc "the next tile's pattern address on the bus at dot 0, from the nametable byte the line before read at 339
(so an MMC3 sees A12 high there when the background is at $1000)")
  (chip-bus (+ (pattern-table) (* (reg nt-byte) 16) (ash (reg v) -12))))

;;; ---- the pixel and the units ------------------------------------------------------------------------------

(definsn dot pixel "01100 ---"
  (:doc "the pixel at the dot less 1 from the background's shifters and the units")
  (let* ((fx (- 15 (reg fine-x)))
         (bg (logior (if (logbitp fx (reg bg-lo)) 1 0) (if (logbitp fx (reg bg-hi)) 2 0)))
         (bgpal (logior (if (logbitp fx (reg at-lo)) 1 0) (if (logbitp fx (reg at-hi)) 2 0)))
         (sp 0) (sppal 0) (front 0) (s0 0))
    (declare (type u8 fx bg bgpal sp sppal front s0))
    (dotimes (i 8)
      (when (and (= sp 0) (or (= (reg unit-on i) 1) (= (reg unit-x i) 0)))
        (let ((p (logior (if (logbitp 7 (reg unit-lo i)) 1 0) (if (logbitp 7 (reg unit-hi i)) 2 0))))
          (declare (type u8 p))
          (when (/= p 0)
            (setq sp p sppal (logand (reg unit-attr i) 3) front (if (logbitp 5 (reg unit-attr i)) 0 1))
            (when (and (= i 0) (= (reg line-sprite0) 1)) (setq s0 1))))))
    (show-dot (- (reg at-dot) 1) (reg at-line) bg bgpal sp sppal front s0 0)))

(definsn dot backdrop "01101 ---"
  (:doc "the pixel with the picture hidden: the backdrop, or the palette entry v points at")
  (let* ((a (logand (reg v) #x3FFF)) (entry (if (>= a #x3F00) (logand a #x1F) 0)))
    (declare (type u16 a) (type u8 entry))
    (show-dot (- (reg at-dot) 1) (reg at-line) 0 0 0 0 0 0 entry)))

(definsn dot units-step "01110 -- shift:1"
  (:doc "the units' dot: a counting unit counts down, rendering or not, and at 0 halts its counter and draws; a
drawing unit shifts when SHIFT is 1 (rendering on), and stays as it is in forced blanking [ACCURACYCOIN \"Stale Sprite
Shift Regs\", \"Stale BG Shift Registers\" 4]")
  (dotimes (i 8)
    (if (or (= (reg unit-on i) 1) (= (reg unit-x i) 0))
        (progn
          (set-reg unit-on i 1)
          (when (= shift 1)
            (set-reg unit-lo i (logand (ash (reg unit-lo i) 1) #xFF))
            (set-reg unit-hi i (logand (ash (reg unit-hi i) 1) #xFF))))
        (set-reg unit-x i (- (reg unit-x i) 1)))))

(definsn dot units-count "01111 ---"
  (:doc "every unit counting again (dot 339 with rendering on)")
  (dotimes (i 8) (set-reg unit-on i 0)))

;;; ---- secondary OAM and the evaluation ---------------------------------------------------------------------

(defun oam2-step ()
  "secondary OAM's address on by one; its wrap past 31 raises the flag that stops it [ACCURACYCOIN \"Frozen OAM2
Increment\", \"Misaligned OAM2 Address\"]"
  (when (= *oam2-full* 0)
    (setq *oam2-addr* (logand (+ *oam2-addr* 1) 31))
    (when (= *oam2-addr* 0) (setq *oam2-full* 1)))
  nil)

(definsn dot oam2-go "10000 ---"
  (:doc "the flag that stops secondary OAM's address cleared")
  (set-reg oam2-full 0))

(definsn dot clear-buffer "10001 ---"
  (set-reg oam-buf #xFF))

(definsn dot clear-write "10010 ---"
  (:doc "the clearing's write: the address on by one, its wrap at dot 64 the flag dot 63 cleared before")
  (progn
    (oam2-write (reg oam2-addr) #xFF)
    (set-reg oam2-addr (logand (+ (reg oam2-addr) 1) 31))))

(defun sprite-height () (if (logbitp 5 *ppu-ctrl*) 16 8))

(defun in-range-p (y line)
  "sprite Y's rows hold LINE (the line it is evaluated on)"
  (declare (type u8 y) (type u16 line))
  (and (>= line y) (< (- line y) (sprite-height))))

(defun eval-on (n)
  "OAMADDR on by N; past the 64th sprite the evaluation only reads (its state 3)"
  (declare (type s32 n))
  (let ((a (+ *oam-addr* n)))
    (declare (type s32 a))
    (when (>= a 256) (setq *eval-state* 3))
    (setq *oam-addr* (logand a #xFF)))
  nil)

(defun eval-read-oam2 ()
  "an even dot whose write is off (secondary OAM full, or OAM read through): it reads secondary OAM at its address
into the buffer instead [ACCURACYCOIN \"$2004 Stress Test\": OAM and OAM2[OAM2Address] by turns]"
  (setq *oam-buf* (oam2-read *oam2-addr*))
  nil)

(definsn dot eval-start "10011 ---"
  (progn
    (set-reg eval-found 0) (set-reg eval-state 0) (set-reg oam2-addr 0) (set-reg eval-sprite0 0) (set-reg eval-m 0)))

(definsn dot eval-read "10100 ---"
  (:doc "an odd dot of the evaluation: OAM at OAMADDR into the buffer")
  (set-reg oam-buf (oam-read (reg oam-addr))))

(definsn dot eval-write "10101 -- first:1"
  (:doc "an even dot acts on the buffer; FIRST: the first one, whose sprite is the line's sprite 0, wherever OAMADDR
started")
  (let ((line (reg at-line)))
    (declare (type u16 line))
    (case (reg eval-state)
      (0 (oam2-write (reg oam2-addr) (reg oam-buf))
         (if (in-range-p (reg oam-buf) line)
             (progn
               (when (= first 1) (set-reg eval-sprite0 1))
               (oam2-step)
               (set-reg eval-m 1) (set-reg eval-state 1)
               (eval-on 1))
             (eval-on 4)))
      (1 (oam2-write (reg oam2-addr) (reg oam-buf))
         (oam2-step)
         (set-reg eval-m (+ (reg eval-m) 1))
         (eval-on 1)
         ;; the X byte gets Y's range check too: out of range, OAMADDR goes back to a multiple of 4, so a misaligned
         ;; OAMADDR realigns [ACCURACYCOIN "Misaligned OAM behavior" 4]
         (when (and (= (reg eval-m) 4) (not (in-range-p (reg oam-buf) line)))
           (set-reg oam-addr (logand (reg oam-addr) #xFC)))
         (when (= (reg eval-m) 4)
           (set-reg eval-found (+ (reg eval-found) 1))
           (set-reg eval-m 0)
           (when (and (< (reg eval-state) 3) (>= (reg eval-found) 8)) (set-reg eval-state 2))
           (when (= (reg eval-state) 1) (set-reg eval-state 0))))
      (2 (if (in-range-p (reg oam-buf) line)
             (progn (set-reg flags-next (logior (reg flags-next) #x20)) (set-reg eval-state 3))
             ;; the bug: the byte index moves with the sprite index, its carry lost
             (eval-on (+ 4 (- (logand (+ (reg oam-addr) 1) 3) (logand (reg oam-addr) 3)))))
         (eval-read-oam2))
      (t (eval-on 4) (eval-read-oam2)))))

;;; ---- the sprites' fetches ---------------------------------------------------------------------------------

(definsn dot oam-rewind "10110 ---"
  (:doc "OAMADDR held at 0")
  (set-reg oam-addr 0))

(definsn dot fetch-start "10111 ---"
  (:doc "the line's units are the sprites the evaluation copied; the pre-render line fetches what secondary OAM still
holds from line 239, or from the last line evaluated before rendering went off, with that evaluation's sprite 0 flag")
  (progn
    (set-reg nunits (reg eval-found)) (set-reg line-sprite0 (reg eval-sprite0)) (set-reg oam2-addr 0)))

(definsn dot oam2-buffer "11000 ---"
  (set-reg oam-buf (oam2-read (reg oam2-addr))))

(definsn dot latch-sprite "11001 - n:2"
  (:doc "secondary OAM's byte at the address into the buffer and the slot's Y, tile, attributes or X")
  (progn
    (set-reg oam-buf (oam2-read (reg oam2-addr)))
    (case n
      (0 (set-reg spr-y (reg oam-buf)))
      (1 (set-reg spr-tile (reg oam-buf)))
      (2 (set-reg spr-attr (reg oam-buf)))
      (t (set-reg spr-x (reg oam-buf))))))

(definsn dot oam2-next "11010 ---" (oam2-step))

(definsn dot name-unused "11011 ---"
  (:doc "a nametable byte read and not used")
  (chip-read (logior #x2000 (logand (reg v) #x0FFF))))

(defun sprite-pattern-addr (line)
  "the pattern address of the slot being fetched, its row for LINE + 1 (8x16: the tile's bit 0 the table)"
  (declare (type u16 line))
  (let* ((top (- (sprite-height) 1)) (row (logand (- (+ line 256) *spr-y*) top))
         (row (if (logbitp 7 *spr-attr*) (- top row) row)) (tile *spr-tile*))
    (declare (type u8 top row tile))
    (if (= (sprite-height) 16)
        (+ (if (logbitp 0 tile) #x1000 0) (* (logand tile #xFE) 16) (if (>= row 8) 16 0) (logand row 7))
        (+ (if (logbitp 3 *ppu-ctrl*) #x1000 0) (* tile 16) (logand row 7)))))

(definsn dot sprite-low "11100 ---"
  (set-reg spr-lo (chip-read (sprite-pattern-addr (reg at-line)))))

(definsn dot sprite-high "11101 ---"
  (set-reg spr-hi (chip-read (+ (sprite-pattern-addr (reg at-line)) 8))))

(defun bit-reverse8 (b)
  (declare (type u8 b))
  (let ((r 0))
    (declare (type u8 r))
    (dotimes (i 8) (when (logbitp i b) (setq r (logior r (ash 1 (- 7 i))))))
    r))

(definsn dot load-unit "11110 slot:3"
  (:doc "the slot's unit loaded from the bytes read from secondary OAM and the pattern; an empty slot fetches tile $FF
and loads transparent, and so does a sprite out of range of the line's low 8 bits: the pre-render line is line 5 here,
so what secondary OAM still holds can be drawn on line 0 [ACCURACYCOIN \"Sprites On Scanline 0\"]")
  (let ((lo (reg spr-lo)) (hi (reg spr-hi)) (top (- (sprite-height) 1)))
    (declare (type u8 lo hi top))
    (when (or (>= slot (reg nunits)) (> (logand (- (logand (reg at-line) 255) (reg spr-y)) 255) top))
      (setq lo 0 hi 0))
    (when (logbitp 6 (reg spr-attr)) (setq lo (bit-reverse8 lo) hi (bit-reverse8 hi)))
    (set-reg unit-lo slot lo) (set-reg unit-hi slot hi)
    (set-reg unit-attr slot (reg spr-attr)) (set-reg unit-x slot (reg spr-x))))

(define-executor run-action dot)
