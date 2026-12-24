;;;; present.lisp - the Mega Drive's picture: the screen's colours and shades, hashed and handed to whoever shows it, once a frame.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The picture itself is src/isa/mdvdp's description (render.lisp). A shade is 0 normal, 1 shadow, 2
;;;; highlight. The screen is as wide as the VDP's mode (320 in H40, 256 in H32) and as tall as its active
;;;; lines (224, or 240 in V30); MD-SIZE says it (width + 65536 x height).
;;;;
;;;; A colour's level: the three bits as eighths of full, linear; a shadow is
;;;; half of that, a highlight half plus a half [MDVDP] "Shadow/highlight"
;;;; *(unverified)*. The console's DAC is not linear (its measured levels
;;;; are not described yet, a choice).
;;;;
;;;; At each frame's end the screen is hashed every *HASH-EVERY* frames
;;;; (--frame-hash: what the tests compare, with no GPU) and shown by MD-SHOW,
;;;; which the binary defines again over the presenter (show.lisp), both
;;;; through src/lib/picture.lisp.

(in-package :sys.md)

(declaim (type u64 *hash-every*) (type u16 *screen-w* *screen-h*))
(defparameter *hash-every* 0)
(defparameter *screen-w* 320)           ; the width the frame's lines were drawn at
(defparameter *screen-h* 224)           ; its active lines

(defun md-size () (+ *screen-w* (ash *screen-h* 16)))

(defun level (c shade)
  "colour bits C (0-7) at SHADE (0 normal, 1 shadow, 2 highlight) -> 0-255"
  (declare (type u8 c shade))
  (case shade
    (1 (floor (* c 255) 14))
    (2 (floor (* (+ c 7) 255) 14))
    (t (floor (* c 255) 7))))

(defun pixel-rgb (p)
  "a colour as BGR333 (CRAM's order: blue in bits 8-6, green 5-3, red 2-0) with its shade in bits 10-9 -> #xRRGGBB"
  (declare (type u16 p))
  (let ((shade (logand (ash p -9) 3)))
    (declare (type u8 shade))
    (logior (ash (level (logand p 7) shade) 16) (ash (level (logand (ash p -3) 7) shade) 8)
            (level (logand (ash p -6) 7) shade))))

;; a 64-bit FNV-1a hash of the screen's RGB, row by row (src/lib/picture.lisp)
(define-picture-hash md-frame-hash (md-size) (x y) (screen-pixel x y))

;; the binary defines it again (show.lisp): no direct calls
(declaim (notinline md-show))
(defun md-show ()
  "show the screen: nothing without a presenter"
  nil)

(defun md-frame ()
  "a frame ended: shown, hashed when asked"
  (picture-frame-end *frames* 1 md-show *hash-every* md-frame-hash (md-size))
  nil)
