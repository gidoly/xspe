;;;; present.lisp - the NES's picture: its colours from the 2C02's signal, the screen's hash and hand-off, a frame's end.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The screen's pixels are src/isa/ppu2c02's (render.lisp keeps its lines): a
;;;; palette entry (6 bits) and PPUMASK's three emphasis bits above them. The colours are
;;;; worked out at power on from the composite signal the 2C02 makes for each of
;;;; the 512, as a television decodes it [NESDEV "NTSC video"]: twelve samples of
;;;; one colour cycle at the measured levels (each luma level's low and high, the
;;;; emphasis's attenuated ones), high in the six samples where (colour + phase)
;;;; mod 12 < 6 (colour 0 always high, colours 13-15 always low, 14-15 at level 1),
;;;; normalised between black (0.312 V) and white (1.100 V); their mean is Y, and
;;;; U and V their sums with the carrier's sine and cosine at (phase + 2.5) x 30
;;;; degrees, twice as strong; R, G and B the usual YUV ones. A choice, said: no
;;;; table of the console's colours is copied. Integers throughout, the sines of
;;;; the 15-degree steps in 16.16.
;;;;
;;;; At each frame's end (VBlank's start, ppu.lisp) the screen is hashed every
;;;; *HASH-EVERY* frames (--frame-hash) and shown by NES-SHOW, which the binary
;;;; defines again over the presenter (show.lisp), both through
;;;; src/lib/picture.lisp as the other machines' are.

(in-package :sys.nes)

(declaim (type u64 *hash-every*) (type (simple-array u32 (512)) *rgb*)
         (type (simple-array s32 (24)) *sin15*))
(defparameter *hash-every* 0)
(defparameter *rgb* (make-array 512 :element-type 'u32 :initial-element 0))   ; each entry's #xRRGGBB
;; sin(15 x k degrees) x 65536
(defparameter *sin15* (make-array 24 :element-type 's32 :initial-contents
                                  '(0 16962 32768 46341 56756 63303 65536 63303 56756 46341 32768 16962
                                    0 -16962 -32768 -46341 -56756 -63303 -65536 -63303 -56756 -46341 -32768 -16962)))

;; the 2C02's levels in mV: each luma level's low, then its high; the same with the emphasis's attenuation
(declaim (type (simple-array u16 (16)) *levels*))
(defparameter *levels* (make-array 16 :element-type 'u16 :initial-contents
                                   '(228 312 552 880 616 840 1100 1100 192 256 448 712 500 676 896 896)))

(defun in-phase-p (c p)
  (declare (type u8 c p))
  (< (mod (+ c p) 12) 6))

(defun channel (x)
  "a 16.16 value of 0 to 1 as a byte, clamped"
  (declare (type s64 x))
  (max 0 (min 255 (floor (+ (* x 255) 32768) 65536))))

(defun palette-power-on ()
  "the 512 colours, from the signal"
  (dotimes (e 512)
    (let* ((color (logand e 15)) (level (if (>= color 14) 1 (logand (ash e -4) 3))) (emph (ash e -6))
           (y 0) (u 0) (v 0))
      (declare (type u8 color level emph) (type s64 y u v))
      (dotimes (p 12)
        (let* ((att (if (and (< color 14)
                             (or (and (logbitp 0 emph) (in-phase-p 12 p)) (and (logbitp 1 emph) (in-phase-p 4 p))
                                 (and (logbitp 2 emph) (in-phase-p 8 p))))
                        8 0))
               (low (aref *levels* (+ level att))) (high (aref *levels* (+ 4 level att)))
               (low (if (= color 0) high low)) (high (if (>= color 13) low high))
               (s (if (in-phase-p color p) high low))
               (n (floor (* (- s 312) 65536) 788))
               (k (mod (+ (* 2 p) 5) 24)))
          (declare (type u16 low high s) (type s64 n) (type u8 att k))
          (setq y (+ y n)
                u (+ u (floor (* n (aref *sin15* k) 2) 65536))
                v (+ v (floor (* n (aref *sin15* (mod (+ k 6) 24)) 2) 65536)))))
      (setq y (floor y 12) u (floor u 12) v (floor v 12))
      (setf (aref *rgb* e)
            (logior (ash (channel (+ y (floor (* 74702 v) 65536))) 16)
                    (ash (channel (- y (floor (* 25863 u) 65536) (floor (* 38052 v) 65536))) 8)
                    (channel (+ y (floor (* 133173 u) 65536)))))))
  nil)

(defun screen-pixel (x y)
  "the screen's pixel at X, Y as #xRRGGBB"
  (declare (type u32 x y))
  (nes-picture-pixel x y))

;; a 64-bit FNV-1a hash of the screen's RGB, row by row (src/lib/picture.lisp)
(define-picture-hash nes-frame-hash +screen-size+ (x y) (screen-pixel x y))

;; the binary defines it again (show.lisp): no direct calls
(declaim (notinline nes-show))
(defun nes-show ()
  "show the screen: nothing without a presenter"
  nil)

(defun frame-end ()
  "a frame ended (VBlank's start): counted, shown and hashed, and FRAME-DONE for the run loop"
  (setq *frames* (wrap 64 (+ *frames* 1)) *frame-done* 1)
  (picture-frame-end *frames* 1 nes-show *hash-every* nes-frame-hash +screen-size+)
  nil)
