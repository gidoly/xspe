;;;; draw.lisp - Varvara's Screen by its instructions (src/isa/uxnscreen) against the same drawn by hand (before.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Random sizes, places (about the edges and below 0), addresses (about the end of the memory), auto bytes and control
;;;; bytes, on layers of random bytes. After each DEO the layers, X, Y and the address have to be the same.

(in-package :sys.varvara)

(declaim (type u64 *seed*))
(defparameter *seed* #x9E3779B97F4A7C15)
(defun rnd (n)
  "a random number below N"
  (declare (type u32 n))
  (let ((x *seed*))
    (declare (type u64 x))
    (setq x (logxor x (wrap 64 (ash x 13))) x (logxor x (ash x -7)) x (logxor x (wrap 64 (ash x 17))) *seed* x)
    (wrap 32 (mod (ash x -20) n))))

(defconstant +most+ 2304)                ; (32 + 16) x (32 + 16)
(declaim (type (simple-array u8 (2304)) *start* *hand*))
(defvar *start* (make-array +most+ :element-type 'u8 :initial-element 0))
(defvar *hand* (make-array +most+ :element-type 'u8 :initial-element 0))

(defun place (size)
  "a coordinate about the screen's edges"
  (declare (type u32 size))
  (wrap 16 (case (rnd 8)
             (0 (- (rnd 20) 12))
             (1 (+ size (- (rnd 20) 10)))
             ((2 3 4 5 6) (rnd (+ size 1)))
             (t (if (= (rnd 4) 0) (rnd 65536) (- (rnd 4) 2))))))

(defun set-up ()
  "a screen of random size and layers, an auto byte, a sprite's bytes, X, Y and the address"
  (screen-resize (if (= (rnd 8) 0) (rnd 33) (+ 9 (rnd 24))) (if (= (rnd 8) 0) (rnd 33) (+ 9 (rnd 24))))
  (dotimes (i +most+) (setf (aref *start* i) (logand (rnd #x10000) 255)))
  (uxn-set-dev8 #x26 (logior (rnd 8) (ash (rnd 16) 4)))
  (screen-out #x26)
  (uxn-set-dev16 #x28 (place *screen-w*)) (screen-out #x29)
  (uxn-set-dev16 #x2a (place *screen-h*)) (screen-out #x2b)
  (let ((a (case (rnd 3) (0 (rnd 256)) (1 (- #x10000 (rnd 64))) (t (rnd #x10000)))))
    (declare (type u32 a))
    (uxn-set-dev16 #x2c (logand a #xFFFF)) (screen-out #x2d)
    (dotimes (i 320) (uxn-set-ram8 (+ (logand a #xFFFF) i) (logand (rnd #x10000) 255))))
  nil)

(defun differs ()
  "how many bytes of the layers are not the hand's"
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (i +most+) (unless (= (layer-at i) (aref *hand* i)) (setq n (+ n 1))))
    n))

(defun both-ways (n)
  "N DEOs of each port -> those after which something differs"
  (declare (type u32 n))
  (let ((wrong 0) (drawn 0))
    (declare (type u32 wrong drawn))
    (dotimes (i n)
      (set-up)
      (let ((port (if (= (logand i 1) 0) #x2e #x2f)) (x *rx*) (y *ry*) (a *ra*) (hx 0) (hy 0) (ha 0))
        (declare (type u8 port) (type (signed-byte 32) x y hx hy) (type u16 a ha))
        (uxn-set-dev8 port (rnd 256))
        (dotimes (k +most+) (set-layer-at k (aref *start* k)))
        (if (= port #x2e) (hand-pixel-deo) (hand-sprite-deo))
        (setq hx *rx* hy *ry* ha *ra*)
        (dotimes (k +most+) (setf (aref *hand* k) (layer-at k)))
        (dotimes (k +most+) (set-layer-at k (aref *start* k)))
        (setq *rx* x *ry* y *ra* a)
        (screen-out port)
        (let ((d (differs)))
          (declare (type u32 d))
          (dotimes (k +most+) (unless (= (aref *hand* k) (aref *start* k)) (setq drawn (+ drawn 1)) (return)))
          (unless (and (= d 0) (= *rx* hx) (= *ry* hy) (= *ra* ha))
            (setq wrong (+ wrong 1))
            (when (< wrong 6)
              (format t "differs: port ~X control ~X size ~D x ~D, ~D bytes~%" port (uxn-dev8 port) *screen-w* *screen-h* d))))))
    (format t "~D DEOs, ~D that drew: ~D differ~%" n drawn wrong)
    wrong))

(both-ways 1500)
