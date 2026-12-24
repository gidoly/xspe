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
          (loop while (= *ppu-line* *pre-line*) do (picture-dot 1000)))
  :line ((y)
         (let ((one-in (random-of 2000 200 60 25 12)))
           (declare (type u32 one-in))
           (setq *writes-left* 14)
           ;; now and then a line begins blank with the address on one of the palette's entries that no picture shows
           (when (= (random-below 12) 0)
             (ppu-write 1 0) (ppu-write 6 #x3F) (ppu-write 6 (random-of #x04 #x08 #x0C #x14 #x18 #x1C)))
           (loop while (= *ppu-line* y) do (picture-dot one-in))))
  :pixel ((x y) (screen-pixel x y))
  :also ((logand *read-sum* 15) (logand (ash *read-sum* -4) 15) (logand (ash *read-sum* -8) 15) (logand (ash *read-sum* -12) 15)
         *s0hit* *ovf* (logand *v* 15) (logand (ash *v* -4) 15) (logand (ash *v* -8) 15) (ash *v* -12)))
