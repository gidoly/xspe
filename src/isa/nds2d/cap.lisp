;;;; cap.lisp - engine A's display capture: a line of its graphics, the 3D picture, VRAM or main memory, into VRAM.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; DISPCAPCNT (4000064h, [GBATEK] "DS Display Capture" *(unverified)*):
;;;; bits 0-4 EVA, 8-12 EVB, 16-17 the VRAM bank written (A-D), 18-19 the
;;;; write offset (x 8000h), 20-21 the size (128 x 128, 256 x 64, 256 x 128,
;;;; 256 x 192), 24 source A (0 the engine's graphics, 1 the 3D picture
;;;; alone), 25 source B (0 the VRAM bank DISPCNT bits 18-19 name, at the
;;;; read offset of bits 26-27, 1 the main memory display), 29-30 what is
;;;; captured (0 A, 1 B, 2 and 3 A and B blended), 31 on (cleared at line
;;;; 192, whatever the size: e2d-vblank). The arithmetic is melonDS's
;;;; GPU.cpp DoCapture as [SCARLETNX-NDSGPU]'s compose.comp has it: 5 bits
;;;; a channel, alpha bit 15. A capture starts at a frame's start
;;;; (e2d-frame-start); each line is captured when the engine draws it.

(in-package :isa.nds2d)

(declaim (type p2c *p2c*))
(defvar *p2c* (make-p2c))       ; a captured pixel's values: of the line being captured, no engine's state

(defmacro p2c-emit (stage)
  `(setf (aref (p2c-program *p2c*) (p2c-steps *p2c*)) ,(p2c-stage stage) (p2c-steps *p2c*) (+ (p2c-steps *p2c*) 1)))

(defun e2d-capture-line (e line)
  "line LINE of the capture into the LCDC bank DISPCAPCNT names, each pixel by cappixel.lisp's rules"
  (declare (type e2d e) (type u32 line))
  (let* ((cap (e2d-capcnt e)) (cnt (e2d-dispcnt e)) (size (bit-field cap 20 2))
         (w (if (= size 0) 128 256))
         (h (cond ((= size 1) 64) ((= size 3) 192) (t 128)))
         (source (bit-field cap 29 2)) (three (bit-at cap 24))
         (roff (if (= (bit-field cnt 16 2) 2) 0 (* (bit-field cap 26 2) #x8000)))
         (rbank (* (bit-field cnt 18 2) #x20000)) (wbank (* (bit-field cap 16 2) #x20000))
         (woff (* (bit-field cap 18 2) #x8000)) (p *p2c*))
    (declare (type u32 cap cnt size w h source three roff rbank wbank woff))
    (when (>= line h) (return-from e2d-capture-line nil))
    (setf (p2c-eva p) (min 16 (bit-field cap 0 5)) (p2c-evb p) (min 16 (bit-field cap 8 5)) (p2c-steps p) 0)
    (if (= three 1) (p2c-emit three) (p2c-emit gfx))
    (case source (0 (p2c-emit take-a)) (1 (p2c-emit take-b)) (t (p2c-emit blend)))
    (dotimes (x w)
      (setf (p2c-a p) (if (= three 1) (e2d-3d e x line) (aref (e2d-shown e) x))
            (p2c-c p) (if (= (bit-at cap 25) 1)
                          (aref (e2d-mmem e) (+ (* line 256) x))
                          (e2d-vram e 16 +sp-lcdc+ (+ rbank (logand (+ roff (* 2 (+ (* line 256) x))) #x1FFFF)))))
      (dotimes (k (p2c-steps p)) (p2c-step p (aref (p2c-program p) k)))
      (e2d-vram-write e 16 +sp-lcdc+ (+ wbank (logand (+ woff (* 2 (+ (* line w) x))) #x1FFFF)) (p2c-out p))))
  nil)

(defun e2d-vblank (e)
  "line 192 begins: a capture begun at the frame's start is done, DISPCAPCNT bit 31 cleared"
  (declare (type e2d e))
  (when (= (e2d-capturing e) 1)
    (setf (aref (e2d-regs e) #x67) (logand (aref (e2d-regs e) #x67) #x7F)
          (e2d-capturing e) 0
          (e2d-captured e) (+ (e2d-captured e) 1)))
  nil)
