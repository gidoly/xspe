;;;; picture.lisp - random states of Varvara's Screen (tests/grv/picstates.lisp): DEOs to its ports, the layers' bytes its picture.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; The rows read are the layers of a screen of up to 40 x 24 dots, the margin with it (56 x 40).

;; given: *screen-w* C6: the screen is at most 40 dots wide here
;; given: *screen-h* E0: and at most 24 high
;; given: *rmx* FE: the auto byte's X move is on or off
;; given: *rmy* FD: its Y move is 0 or 2
;; given: *rdx* F7: a step is 0 or 8
;; given: *rdy* F7: a step is 0 or 8
;; given: *rma* F7: the address's step is 0 or 8
;; given: *rml* F0: the sprite's count is 4 bits
;; given: *blend-lut* FF: a constant table
;; equal: 32 as 33 in (set-reg left (wrap 32: the register has 32 bits
;; equal: 32 as 33 in (set-reg src (wrap 32: the register has 32 bits

(in-package :sys.varvara)

(defun port16 (port v)
  (declare (type u8 port) (type u32 v))
  (uxn-set-dev16 port (logand v #xFFFF))
  (screen-out (+ port 1))
  nil)

(defun about (size)
  "a coordinate about the screen's edges"
  (declare (type u32 size))
  (wrap 16 (case (random-below 4)
             (0 (- (random-below 20) 12))
             (1 (if (= (random-below 3) 0) size (+ size (- (random-below 20) 10))))
             (2 (random-below 34))
             (t (if (= (random-below 4) 0) (random-below 65536) (- (random-below 4) 2))))))

(defun screen-set (w h)
  (declare (type u32 w h))
  (uxn-set-dev16 #x22 w) (screen-out #x23)
  (uxn-set-dev16 #x24 h) (screen-out #x25)
  nil)

(defun picture-deo ()
  "a register of the Screen written, or a DEO that draws"
  (case (random-below 16)
    (0 (uxn-set-dev8 #x26 (logior (random-below 8) (ash (random-below 16) 4))) (screen-out #x26))
    (1 (port16 #x28 (about *screen-w*)))
    (2 (port16 #x2a (about *screen-h*)))
    (3 (port16 #x2c (random-of (random-below 256) (- #x10000 (random-below 64)) (random-below #x10000))))
    (4 (if (= (random-below 8) 0) (screen-set (random-of 0 1 40 (random-below 41)) (random-of 0 1 24 (random-below 25))) nil))
    ((5 6 7 8 9) (uxn-set-dev8 #x2e (random-below 256)) (screen-out #x2e))
    (t (dotimes (i 20)
         (uxn-set-ram8 (+ *ra* i) (logand (random-bits) 255)))
       (uxn-set-dev8 #x2f (random-below 256)) (screen-out #x2f)))
  nil)

(define-picture-states varvara-picture
  :size (56 40) :states 6
  :state ((k)
          (screen-set (if (= k 0) 40 (random-of 40 17 (random-below 41))) (if (= k 0) 24 (random-of 24 9 (random-below 25))))
          (dotimes (i 2240) (set-layer-at i (logand (random-bits) 255)))
          (dotimes (i 400) (uxn-set-ram8 i (logand (random-bits) 255)) (uxn-set-ram8 (+ #xFFC0 i) (logand (random-bits) 255))))
  :line ((y) (dotimes (i 6) (picture-deo)))
  :pixel ((x y) (layer-at (+ (* y 56) x)))
  :also ((logand *rx* 15) (logand (ash *rx* -4) 15) (logand (ash *rx* -8) 15) (logand (ash *ry* -0) 15) (logand (ash *ry* -4) 15)
         (logand (ash *ry* -8) 15) (logand *ra* 15) (logand (ash *ra* -4) 15) (logand (ash *ra* -8) 15) (ash *ra* -12)))
