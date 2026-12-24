;;;; picture.lisp - random states of the a2600's picture (tests/grv/picstates.lisp): the TIA's registers written while the beam is on the line.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;; equal: 32 as 33 in (:beam 32: room for a span more, and no line has 32 (a program writes in fewer than half of the 53 cycles a line shows)
;; equal: 1 as 2 in (:beam 32: a bit more for what is 0 or 1

(in-package :sys.a2600)

(defun picture-write ()
  "a register that the picture or an object sees, and a byte for it"
  (let ((r (case (random-below 12)
             (0 (if (= (random-below 6) 0) 3 1))                ; RSYNC, VBLANK
             ((1 2) (+ 6 (random-below 4)))                     ; the colours
             (3 #x0A)                                           ; CTRLPF
             ((4 5) (+ #x0D (random-below 3)))                  ; the playfield
             (6 (+ #x10 (random-below 5)))                      ; an object starts here
             ((7 8) (+ #x1B (random-below 5)))                  ; its shape, or whether it is there
             (9 (random-of 4 5 #x0B #x0C))                      ; its copies and size, its mirror
             (10 (+ #x20 (random-below 10)))                    ; its motion, its delay, a missile on its player
             (t (random-of #x2A #x2B #x2C #x2C)))))             ; HMOVE, HMCLR, CXCLR
    (declare (type u32 r))
    (tia-write r (if (= r 1) (logior (logand (random-bits) #xFD) (random-of 0 0 0 2)) (logand (random-of (random-bits) (random-bits) 0 255) 255))))
  nil)

(defun picture-cycle (one-in)
  "a cycle of the processor, one in ONE-IN with a write as it ends; no instruction writes twice without a cycle between -> 1: it wrote"
  (declare (type u32 one-in))
  (dotimes (i 3) (tia-tick))
  (if (= (random-below one-in) 0) (progn (picture-write) 1) 0))

(defun picture-cycles (one-in line)
  "cycles until the line is over, LINE its number"
  (declare (type u32 one-in line))
  (let ((wrote 0))
    (declare (type u32 wrote))
    (loop while (= *frame-lines* line) do
      (if (= wrote 1) (progn (dotimes (i 3) (tia-tick)) (setq wrote 0)) (setq wrote (picture-cycle one-in)))))
  nil)

(define-picture-states tia-picture-of
  :size (160 264) :states 6
  :state ((k)
          (setq *region* (case (mod k 3) (0 +ntsc+) (1 +pal+) (t +secam+)))
          (tia-power-on)
          (loop for r from 4 below #x20 do (tia-write r (logand (random-bits) 255)) (dotimes (i 3) (tia-tick)))
          (dotimes (i 200) (picture-cycle 3))
          (loop while (/= *hclk* 0) do (tia-tick))
          (setq *frame-lines* (win-first)))
  :line ((y)
         (picture-cycles (random-of 1000 60 15 4 1) *frame-lines*))
  :pixel ((x y) (if (< y (win-height)) (tia-picture-pixel x y) 0))
  :also ((logior (aref *cx* 0) (ash (aref *cx* 1) 8) (ash (aref *cx* 2) 16) (ash (aref *cx* 3) 24))
         (logior (aref *cx* 4) (ash (aref *cx* 5) 8) (ash (aref *cx* 6) 16) (ash (aref *cx* 7) 24))))
