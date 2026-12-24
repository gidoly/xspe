;;;; render.lisp - the VDP's picture, the machine's side: what each line's words are, and what the search tells.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The picture is src/isa/mdvdp/mode5.lisp's description. Each line is taken at its start (vdp.lisp) from the
;;;; registers, VRAM, CRAM and VSRAM as they are then.

(in-package :sys.md)

(declaim (type u8 *said-size*))
(defparameter *said-size* 0)

(defun colour-rgb (i)
  "colour number I of the picture (a CRAM index, plus 64 times the shade) as #xRRGGBB"
  (declare (type u32 i))
  (pixel-rgb (logior (cram-bgr (logand i #x3F)) (ash (ash i -6) 9))))

(define-layer-rows md-vdp isa.mdvdp:mode5
  (vram i (mem-read 8 (+ +vram+ i)) :page 512 :marks *md-vram-marks*)
  (vsram i (if (< i 40) (mem-read 16 (+ +vsram+ (* 2 i)) :be) 0) :page 64 :marks *md-vsram-marks*)
  (r i (vreg i))
  (colours i (colour-rgb i) :page 64 :marks *md-colour-marks*)
  (overflow n (setq *vovr* 1))
  (collision n (setq *vcol* 1)))

(defun plane-size-said ()
  "register 16's value 2 is not valid: the picture takes 32 cells, said once"
  (when (and (= *said-size* 0) (display-on-p) (or (= (logand (vreg 16) 3) 2) (= (logand (ash (vreg 16) -4) 3) 2)))
    (setq *said-size* 1)
    (say 0 "md: a plane size of register 16's value 2 is not valid: drawn as 32 cells"))
  nil)

(defun render-line (y)
  "line Y of the active display begins"
  (declare (type u32 y))
  (setq *screen-w* (if (h40-p) 320 256))
  (plane-size-said)
  (md-vdp-line y)
  nil)

(defun screen-pixel (x y)
  "the screen's pixel at X, Y as #xRRGGBB"
  (declare (type u32 x y))
  (md-vdp-pixel x y))
