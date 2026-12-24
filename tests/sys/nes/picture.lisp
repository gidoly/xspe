;;;; picture.lisp - random states of the NES's picture (tests/grv/picstates.lisp): the PPU's registers, its palette and its
;;;; memories written and read at random dots inside the lines.
;;;; SPDX-License-Identifier: GPL-3.0-or-later


;; given: *fine-x* F8: PPUSCROLL keeps three bits
;; given: *unit-on* FE: it is 0 or 1
;; given: *line-sprite0* FE: it is 0 or 1
;; given: *v* 8000: the address has 15 bits
;; given: guest memory C0: the palette keeps six bits
;; given: *nunits* F0: the evaluation finds eight sprites at most
;; given: (< *eval-state* 3): a copied sprite leaves the state at 1, or at 3 past the last sprite; the overflow's search, 2, begins there

;; the registers (state.lisp): their types, and their values before power on
;; equal: <= as < in 'u8 'u16: a register of 8 bits is held in 16, and what is written to it is cut to its bits first
;; equal: 8 as 9 in 'u8 'u16: no register has 9 bits
;; equal: 8 as 9 in * 8 0: a bit more, or a ninth unit that no dot reads; what is written is cut to 8 bits first
;; equal: 8 as 9 in * 8 #xFF: a bit more; what is written is cut to 8 bits first
;; equal: 16 as 17 in * 16 0: the type is the same, and what is written is cut to 16 bits first
;; equal: 0 as 1 in * 16 0: power on writes it, or the chip leaves it undefined there and a line writes it before it is read
;; equal: 0 as 1 in * 8 0: power on writes it, or the chip leaves it undefined there and a line writes it before it is read (EVAL-FOUND's is seen)
;; equal: #xFF as 254 in * 8 #xFF: before power on; a line writes it before it is read
;; equal: #xFF as 256 in * 8 #xFF: before power on; a line writes it before it is read

;; the dots (schedule.lisp)
;; equal: 8 as 9 in (length list): no dot has nine actions
;; equal: 341 as 342 in (length list): the error's words
;; equal: 1364 as 1365 in simple-array u64: the type of the table alone
;; equal: 1364 as 1365 in make-array 1364: a word more, which no dot reads
;; equal: 0 as 1 in make-array 1364: a word of 1 is action 0, none
;; equal: 0 as 1 in pattern-on-bus: the cartridge's bus alone sees it (an MMC3 counts by it), no picture does
;; equal: 257 as 258 in reload :phase: 8 dots divide the range, and the dot more is not at the phase
;; equal: 337 as 338 in reload :phase: 8 dots divide the range, and the dot more is not at the phase
;; equal: 336 as 337 in name-byte :phase: the dot more reads the byte that the clause of 337 reads there too
;; equal: 256 as 257 in attribute-byte :phase: the dot more is not at the phase
;; equal: 336 as 337 in attribute-byte :phase: the dot more is not at the phase
;; equal: 256 as 257 in pattern-low :phase: the dot more is not at the phase
;; equal: 336 as 337 in pattern-low :phase: the dot more is not at the phase
;; equal: 256 as 257 in pattern-high :phase: the dot more is not at the phase
;; equal: 336 as 337 in pattern-high :phase: the dot more is not at the phase
;; equal: 256 as 257 in coarse-x :phase: the dot more is not at the phase
;; equal: 336 as 337 in coarse-x :phase: the dot more is not at the phase
;; equal: 64 as 65 in clear-buffer: at dot 65 the evaluation's read fills the buffer after it
;; equal: 64 as 65 in clear-write :phase: the dot more is not at the phase
;; equal: 256 as 257 in eval-write :phase: the dot more is not at the phase
;; equal: 0 as 1 in name-unused: the byte is not used; the cartridge's bus alone sees the read
;; equal: 2 as 3 in name-unused: the byte is not used; the cartridge's bus alone sees the read
;; equal: 257 as 258 in name-unused: the byte is not used; the cartridge's bus alone sees the read
;; equal: 320 as 321 in name-unused: the byte is not used; the cartridge's bus alone sees the read
;; equal: 320 as 321 in sprite-low :phase: the dot more is not at the phase
;; equal: 320 as 321 in sprite-high :phase: the dot more is not at the phase
;; equal: 320 as 321 in load-unit :phase: the dot more is not at the phase

;; the actions (actions.lisp)
;; equal: #xFFFF as 65534 in (set-reg bg-lo (logand (ash: the shift leaves bit 0 clear
;; equal: #xFF00 as 65281 in (set-reg bg-lo (logior: a dot that reloads has shifted first, which leaves bit 0 clear
;; equal: -12 as -11 in (chip-bus: the cartridge's bus alone sees it, no picture does
;; equal: 16 as 17 in (chip-bus: the cartridge's bus alone sees it, no picture does
;; equal: 0 as 1 in (sp 0) (sppal 0) (front 0) (s0 0): SPPAL and FRONT are read with a sprite's pixel alone, which sets them
;; equal: #x3F00 as 16129 in (entry (if (>= a #x3F00): the entry of #x3F00 is 0 too
;; equal: >= as > in (entry (if (>= a #x3F00): the entry of #x3F00 is 0 too
;; equal: 0 as 1 in 0 0 0 0 0 0 entry: with both hidden no pixel is opaque, whatever it is
;; equal: #xFF as 254 in (set-reg unit-lo i (logand (ash: the shift leaves bit 0 clear
;; equal: #xFF as 254 in (set-reg unit-hi i (logand (ash: the shift leaves bit 0 clear
;; equal: 0 as 1 in (set-reg eval-sprite0 0) (set-reg eval-m 0): of EVAL-M, which a sprite's first byte sets to 1 before it is read
;; equal: 0 as 1 in (set-reg eval-m 0): a sprite's first byte sets it to 1 before it is read
;; equal: 3 as 2 in (when (and (< (reg eval-state) 3): the state is 1 or 3 there
;; equal: #x20 as 33 in (logior (reg flags-next) #x20): of the flags, bits 5 and 6 are read alone
;; equal: 3 as 4 in (logior (reg flags-next) #x20): every state from 3 on only reads
;; equal: #x0FFF as 4094 in (chip-read (logior #x2000 (logand (reg v) #x0FFF)))): of NAME-UNUSED, whose byte is not used; the cartridge's bus alone sees the read
;; equal: #x0FFF as 4096 in (chip-read (logior #x2000 (logand (reg v) #x0FFF)))): of NAME-UNUSED, whose byte is not used; the cartridge's bus alone sees the read
;; equal: #x2000 as 0 in (chip-read (logior #x2000 (logand (reg v) #x0FFF)))): of NAME-UNUSED, whose byte is not used; the cartridge's bus alone sees the read
;; equal: #x2000 as 8193 in (chip-read (logior #x2000 (logand (reg v) #x0FFF)))): of NAME-UNUSED, whose byte is not used; the cartridge's bus alone sees the read
;; equal: 255 as 254 in (when (or (>= slot (reg nunits)): of the difference, whose bit 0 decides nothing beside a height less 1, which is odd

;; the pixel (pixel.lisp)
;; equal: 1 as 2 in (:beam 32: a value's most only says how many bits it has
;; equal: 3 as 2 in (:beam 32: a value's most only says how many bits it has
;; equal: 3 as 4 in (:beam 32: a value's most only says how many bits it has
;; equal: 31 as 30 in (:beam 32: a value's most only says how many bits it has
;; equal: 32 as 33 in (:beam 32: the word's bits, and its values need fewer
;; equal: 0 as 1 in (:backdrop 0): the layer behind is always shown over it

;; No state sees these eleven faults yet, each of which shows only when the picture is switched on or off, or an address
;; written, at the very dot: in schedule.lisp the second NAME-BYTE's 337 as 338 and 339 as 340, OAM2-GO's 63 as 62 and 64,
;; 255 as 254 and 256, 339 as 340, CLEAR-WRITE's 2 as 3 and 4 as 5, OAM-REWIND's 257 as 258, the hidden UNITS-STEP's 256 as 257

(in-package :sys.nes)

(declaim (type u32 *read-sum* *writes-left*))
(defparameter *read-sum* 0 "what the processor read, folded")
(defparameter *writes-left* 0 "how many more writes this line takes")

(defun read-back (r)
  (declare (type u8 r))
  (setq *read-sum* (wrap 32 (+ (* *read-sum* 31) (ppu-read r) 1)))
  nil)

(defun some-mask ()
  "PPUMASK, most often with the picture shown"
  (if (= (random-below 4) 0) (logand (random-bits) 255) (logior #x18 (logand (random-bits) #xE7))))

(defun picture-write ()
  "a write or a read of the processor's, or of the palette"
  (case (random-below 14)
    (0 (ppu-write 0 (logand (random-bits) 255)))
    ((1 2) (ppu-write 1 (some-mask)))
    (3 (ppu-write 3 (logand (random-bits) 255)))
    (4 (ppu-write 4 (logand (random-bits) 255)))
    (5 (ppu-write 5 (logand (random-bits) 255)))
    ;; often into the palette, where a forced blank shows the entry, or to its edge; sometimes then blank at once
    (6 (ppu-write 6 (random-of #x3F #x3F #x3E (logand (random-bits) #x3F)))
       (ppu-write 6 (random-of (random-below 32) (random-of #x04 #x08 #x0C #x00) #xFF (logand (random-bits) 255)))
       (when (= (random-below 3) 0) (ppu-write 1 (logand (random-bits) #xE1))))
    (7 (ppu-write 7 (logand (random-bits) 255)))
    ((8 9) (ppu-mem-write (+ #x3F00 (random-below 32)) (logand (random-bits) 255)))
    ((10 11) (read-back 2))
    (12 (read-back 4))
    (t (read-back 7)))
  nil)

(defun picture-dot (one-in)
  "one dot, and before it one in ONE-IN a write or a read"
  (declare (type u32 one-in))
  (setq *master* (+ *master* 4) *ppu-next* (+ *master* 4))
  (when (and (> *writes-left* 0) (= (random-below one-in) 0))
    (setq *writes-left* (- *writes-left* 1))
    (picture-write))
  (ppu-dot)
  nil)

(defun picture-shown (mask)
  "PPUMASK from the next dot on"
  (declare (type u8 mask))
  (setq *mask-next* mask *mask-in* 1)
  nil)

(defun picture-until (dot)
  "the line up to DOT, as it is"
  (declare (type u32 dot))
  (loop while (< *ppu-dot* dot) do (picture-dot 1000000))
  nil)

(defun picture-sprites (line n)
  "N sprites are in LINE's range, spread over OAM up to its last one, or all among its first 17; the others lie below LINE"
  (declare (type u32 line n))
  (let* ((s (random-of 7 7 2)) (end (if (= s 7) 63 16)))
    (declare (type u32 s end))
    (dotimes (i 64) (mem-write 8 (+ +oam+ (* 4 i)) (+ line 1 (random-below (- 255 line)))))
    (dotimes (i n)
      (mem-write 8 (+ +oam+ (* 4 (if (= i 0) end (+ (* s i) (random-below s))))) (max 0 (- line (random-below 8))))))
  nil)

(define-picture-states nes-picture-of
  :size (256 240) :states 4
  :state ((k)
          (setq *tv* (if (= k 3) 2 1) *pre-line* (if (= k 3) 311 261) *prg-size* 32768 *chr-size* 8192 *chr-ram* 1
                *prg-ram-size* 0 *mapper* 0 *mirror* (logand k 1) *battery* 0 *audio-on* 0 *read-sum* 0)
          (nes-power-on)
          (dotimes (i 8192) (chr-write i (logand (random-bits) 255)))
          (dotimes (i #x800) (mem-write 8 (+ +ciram+ i) (logand (random-bits) 255)))
          ;; sprites over the whole screen, a third of them near its top and some on one line
          (dotimes (i 64)
            (mem-write 8 (+ +oam+ (* 4 i)) (random-of (random-below 240) (random-below 240) (random-below 24)))
            (mem-write 8 (+ +oam+ (* 4 i) 1) (logand (random-bits) 255))
            (mem-write 8 (+ +oam+ (* 4 i) 2) (logand (random-bits) 255))
            (mem-write 8 (+ +oam+ (* 4 i) 3) (logand (random-bits) 255)))
          (dotimes (i 32) (ppu-mem-write (+ #x3F00 i) (logand (random-bits) 63)))
          (setq *ppu-ready* 1 *ppu-line* *pre-line* *ppu-dot* 0)
          (ppu-write 0 (logand (random-bits) 255))
          (ppu-write 1 (some-mask))
          (ppu-write 5 (logand (random-bits) 255))
          (ppu-write 5 (logand (random-bits) 255))
          ;; the scroll written between the dots that copy its columns and its rows: another column's low bit
          (picture-until 260)
          (ppu-write 5 (logior (logand (random-bits) #xF7) (ash (logxor (logand *v* 1) 1) 3)))
          (ppu-write 5 (logand (random-bits) 255))
          ;; the rows are copied up to dot 304 while the picture is shown: a scroll written after it, or shown at dot 280 alone
          (when (= k 1) (picture-until 281) (picture-shown 0))
          (picture-until 305)
          (ppu-write 5 0)
          (ppu-write 5 (logand (random-bits) 255))
          (when (= k 1) (picture-shown #x1E))
          ;; after power on the evaluation has found no sprite: slot 0 holds tile #xFF, opaque here, at the right edge
          (when (= k 0)
            (dotimes (i 16) (chr-write (+ #x0FF0 i) 255) (chr-write (+ #x1FF0 i) 255))
            (picture-shown #x14))
          (loop while (= *ppu-line* *pre-line*) do (picture-dot 1000)))
  :line ((y)
         ;; often two bursts of writes, at dots where a part of the line's work begins or ends
         (let ((one-in (random-of 2000 200 60 25 12)) (burst (random-below 3)) (at (random-of 0 58 250 258 316 334)) (then (random-of 316 332 334)))
           (declare (type u32 one-in burst at then))
           ;; each line has its own sprite 0 hit and overflow
           (setq *writes-left* 14 *s0hit* 0 *ovf* 0)
           ;; OAM's last sprite is the line's eighth, or the third with slots left empty at the top of the screen
           (cond ((< y 7) (picture-sprites y (random-of 3 3 8)))
                 ((= (random-below 6) 0) (picture-sprites y 8)))
           ;; sprite 0 on the next line, its first dots at the right edge: the last dot has no hit
           (when (= (random-below 3) 0)
             (mem-write 8 +oam+ (max 0 (- y (random-below 8))))
             (mem-write 8 (+ +oam+ 3) (- 255 (random-below 6))))
           ;; a line that begins blank, and is shown while the units still count
           (when (= (random-below 10) 0)
             (picture-shown 0)
             (picture-until (+ 8 (random-below 100)))
             (picture-shown #x1E))
           ;; eight sprites, and the evaluation held for some dots: the last byte goes to secondary OAM near dot 255
           (when (= (random-below 10) 0)
             (picture-shown #x1E)
             (picture-sprites y 8)
             (picture-until 80)
             (picture-shown 0)
             (picture-until (random-of 92 94 95 96))
             (picture-shown #x1E))
           ;; now and then a line begins blank with the address on one of the palette's entries that no picture shows
           (when (= (random-below 12) 0)
             (ppu-write 1 0) (ppu-write 6 #x3F) (ppu-write 6 (random-of #x04 #x08 #x0C #x14 #x18 #x1C)))
           (when (= burst 0) (setq *writes-left* 24))
           (loop while (= *ppu-line* y)
                 do (picture-dot (if (and (= burst 0) (or (< (logand (- *ppu-dot* at) 1023) 12) (< (logand (- *ppu-dot* then) 1023) 9))) 2 one-in)))))
  :pixel ((x y) (screen-pixel x y))
  :also ((logand *read-sum* 15) (logand (ash *read-sum* -4) 15) (logand (ash *read-sum* -8) 15) (logand (ash *read-sum* -12) 15)
         *s0hit* *ovf* (logand *v* 15) (logand (ash *v* -4) 15) (logand (ash *v* -8) 15) (ash *v* -12)))
