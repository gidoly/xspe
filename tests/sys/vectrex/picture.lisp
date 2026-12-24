;;;; picture.lisp - random states of the Vectrex's phosphor (tests/grv/picstates.lisp): beam steps and segments.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;; equal: 32 as 33 in (wrap 32 (screen-x from-x)): the register has 32 bits
;; equal: 32 as 33 in (wrap 32 (screen-x nx)): the register has 32 bits
;; equal: 32 as 33 in (wrap 32 across): the register has 32 bits
;; equal: 255 as 256 in (min 255 (* z 2)): Z has 7 bits, so twice Z is 254 at the most
;; equal: 255 as 254 in (min 255 (* z 2)): twice Z is 254 at the most, and even
;; equal: < as <= in (if (< ax bx) 1 -1): where both ends have the same column, or the same row, the walk never steps that way
;; equal: 1 as 2 in (set-reg done 1): the walk stays at its last dot, which is drawn again
;; equal: < as <= in (< at-x (reg w)): outside the screen the machine gives 255 as what is lit there, and nothing is brighter
;; equal: > as >= in (> (reg bright) (reg cur)): the byte that is there is written again

(in-package :sys.vectrex)

(defun near-end (half)
  "a beam coordinate, mostly about the screen's edges"
  (declare (type s32 half))
  (the s32 (case (if (= (random-below 8) 0) 4 (random-below 4))
             (4 (random-of (- half) (- (- half) 1) (- half 1) half)) (0 (- (random-below 40) 20 half)) (1 (+ half (- (random-below 40) 20)))
             (2 (- (random-below 600) 300)) (t (- (random-below (* 2 half)) half)))))

(defun picture-op ()
  "a step of the beam from a random state, or a segment"
  (if (= (random-below 4) 0)
      (let ((x0 (- (random-below 300) 20)) (y0 (- (random-below 360) 20)))
        (declare (type s32 x0 y0))
        (vec-draw-line x0 y0 (+ x0 (- (random-below 80) 40)) (+ y0 (- (random-below 80) 40))
                       (random-of 0 1 255 (random-below 256))))
      (progn
        (setq *beam-x* (near-end 8192) *beam-y* (near-end 10240)
              *dac-x* (- (random-below 256) 128) *dac-y* (- (random-below 256) 128)
              *dac-z* (random-of 0 1 126 127 (random-below 128))
              *beam-zero* (if (= (random-below 8) 0) 0 1) *beam-ramp* (if (= (random-below 6) 0) 1 0)
              *beam-blank* (if (= (random-below 4) 0) 0 1))
        (vec-beam-step (random-of 0 1 2 (random-below 40) (random-below 160)))))
  nil)

(define-picture-states vectrex-picture
  :size (256 320) :states 3
  :state ((k)
          (vec-power-on 1)
          (dotimes (i (* +screen-w+ +screen-h+))
            ;; what stands at a byte is a mix of all of its number's bits
            (let ((v (wrap 64 (* (+ i 1 (* k 81920)) #x9E3779B97F4A7C15))))
              (declare (type u64 v))
              (setq v (logxor v (ash v -29)))
              (mem-write 8 (+ +fb+ i) (logand (ash v -40) 255)))))
  :line ((y) (if (= (logand y 1) 0) (picture-op) nil))
  :pixel ((x y) (mem-read 8 (+ +fb+ (* y +screen-w+) x)))
  :also ((logand *beam-x* 15) (logand (ash *beam-x* -4) 15) (logand (ash *beam-x* -8) 15) (logand (ash *beam-x* -13) 15)
         (logand *beam-y* 15) (logand (ash *beam-y* -4) 15) (logand (ash *beam-y* -8) 15) (logand (ash *beam-y* -13) 15)
         (logand *vec-draws* 15) (logand (ash *vec-draws* -4) 15)))
