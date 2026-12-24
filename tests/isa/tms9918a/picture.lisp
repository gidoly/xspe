;;;; picture.lisp - random states of the TMS9918A's picture (tests/grv/picstates.lisp), written through its ports.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;; given: (>= y +tms-h+): no machine begins a line below the picture
;; equal: 0 as 1 in (across (if inside (- x 8) 0)): what is read beside the 240 dots of text is not shown
;; equal: 2 as 1 in (logbitp (- 7 (mod across 6)) dots))) (:colour ink) (:rank 2)): no mode with M1 has sprites to be behind of
;; equal: 2 as 1 in (< (mod (- (max x 8) 8) 6) 4))) (:colour ink) (:rank 2)): no mode with M1 has sprites to be behind of
;; equal: 8 as 9 in (< (mod (- (max x 8) 8) 6) 4): the first two dots of a bar have one colour
;; equal: #xE0 as 192 in (if (>= top #xE0): a sprite of 192 to 223 begins below the picture, or ends above it
;; equal: 0 as 1 in (if large (vram (+ at 16)) 0): a small sprite has no sixteenth dot

(in-package :dev.video.tms9918)

(defun picture-reg (n v) (declare (type u32 n v)) (tms-write-ctrl (logand v 255)) (tms-write-ctrl (logior #x80 n)) nil)
(defun picture-at (at) (declare (type u32 at)) (tms-write-ctrl (logand at 255)) (tms-write-ctrl (logior #x40 (logand (ash at -8) #x3F))) nil)
(defun picture-byte (v) (declare (type u32 v)) (tms-write-data (logand v 255)) nil)

(defun picture-mode (mode)
  "MODE 0 to 7: M1, M2 and M3 as its bits 0 to 2; 8: the display off. The sprites' size with it"
  (declare (type u32 mode))
  (picture-reg 0 (logior (logand (random-bits) #xFD) (if (logbitp 2 mode) 2 0)))
  (picture-reg 1 (logior (logand (random-bits) #xA7) (if (= mode 8) 0 #x40) (if (logbitp 0 mode) #x10 0) (if (logbitp 1 mode) 8 0)))
  nil)

(defun picture-sprites (near)
  "a table of sprites, most of them on a few lines about NEAR and near one another; in some the end mark"
  (declare (type u32 near))
  (picture-at (ash (logand (aref *tms-regs* 5) 127) 7))
  (let ((end (random-of 32 32 (random-below 32))) (left (random-below 256)))
    (declare (type u32 end left))
    (dotimes (n 32)
      (picture-byte (if (= n end) #xD0 (random-of (random-bits) (+ near (random-below 24)) (+ near (random-below 200)) (random-of #xCF #xD1 #xDF #xE0 #xE1 #xFF))))
      (picture-byte (random-of (random-bits) (+ left (random-below 40)) (random-below 34) (+ 220 (random-below 36))))
      (picture-byte (random-bits))
      (picture-byte (random-of (random-bits) (random-bits) (logand (random-bits) #xF0)))))
  nil)

;; a line is made; pixel.lisp makes it twice
(declaim (notinline picture-line))
(defun picture-line (y) (declare (type u32 y)) (tms-line y) nil)

(define-picture-states tms-picture
  :size (256 192) :states 27
  :state ((k)
          (tms-reset)
          (picture-at 0)
          (dotimes (i 16384) (picture-byte (random-of (random-bits) (random-bits) (random-of 0 255 #xF0 #x0F))))
          (picture-mode (mod k 9))
          (loop for n from 2 below 8 do (picture-reg n (random-bits)))
          (when (= (random-below 4) 0) (picture-reg 7 (logand (random-bits) #x0F)))
          (picture-sprites (random-below 192)))
  :line ((y)
         ;; in every second one the program writes between the lines
         (when (= (logand (aref *tms-regs* 6) 8) 0)
           (case (random-below 32)
             (0 (picture-mode (random-below 9)))
             (1 (picture-reg (+ 2 (random-below 6)) (random-bits)))
             (2 (picture-at (random-below 16384)) (dotimes (i 40) (picture-byte (random-bits))))
             (3 (picture-sprites y))
             (t nil)))
         (when (= (random-below 40) 0) (tms-vblank))
         (when (= (random-below 20) 0) (tms-read-status))
         (picture-line y))
  :pixel ((x y) (tms-pixel x y))
  :also (*tms-status*))
