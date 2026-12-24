;;;; beam.lisp - a vector screen's beam as instructions: the integrators' step, a segment's set-up, its walk and its dots.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The beam's place is in signed fixed point with 6 bits of fraction, 0 at the screen's centre, held to the screen. A word
;;;; is a stage's number above the signals ZERO, RAMP and BLANK as the chip's lines are (ZERO and RAMP at 0 act, BLANK at 1
;;;; lights):
;;;;
;;;;   INTEGRATE  once a step of DT cycles: the signals choose what the beam does; X0 Y0 X1 Y1 the segment on the screen,
;;;;              KEEP 1 where it is drawn, its brightness in BRIGHT
;;;;   LINE       the segment's set-up
;;;;   WALK       one step along it, DONE where the walk is at its end
;;;;   PLOT       the dot PX, PY: KEEP 1 where it is on the screen and brighter than CUR, the brightness there
;;;;
;;;; The walk is Bresenham's, a dot from the one before it, so it is run one step after another. The memory of the screen's
;;;; brightness is the machine's (src/sys/vectrex).

(in-package :isa.vecbeam)

(defstruct (vector-beam (:conc-name vb-))
  (x 0 :type u32) (y 0 :type u32) (dac-x 0 :type u32) (dac-y 0 :type u32) (z 0 :type u32) (w 0 :type u32) (h 0 :type u32) (dt 0 :type u32)
  (x0 0 :type u32) (y0 0 :type u32) (x1 0 :type u32) (y1 0 :type u32)
  (dx 0 :type u32) (dy 0 :type u32) (sx 0 :type u32) (sy 0 :type u32) (err 0 :type u32) (px 0 :type u32) (py 0 :type u32)
  (bright 0 :type u32) (cur 0 :type u32) (keep 0 :type u32) (done 0 :type u32))

(defregs vector-beam
  (x :width 32 :slot vb-x) (y :width 32 :slot vb-y) (dac-x :width 32 :slot vb-dac-x) (dac-y :width 32 :slot vb-dac-y)
  (z :width 7 :slot vb-z) (w :width 16 :slot vb-w) (h :width 16 :slot vb-h) (dt :width 32 :slot vb-dt)
  (x0 :width 32 :slot vb-x0) (y0 :width 32 :slot vb-y0) (x1 :width 32 :slot vb-x1) (y1 :width 32 :slot vb-y1)
  (dx :width 32 :slot vb-dx) (dy :width 32 :slot vb-dy) (sx :width 32 :slot vb-sx) (sy :width 32 :slot vb-sy)
  (err :width 32 :slot vb-err) (px :width 32 :slot vb-px) (py :width 32 :slot vb-py)
  (bright :width 8 :slot vb-bright) (cur :width 8 :slot vb-cur) (keep :width 1 :slot vb-keep) (done :width 1 :slot vb-done))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +beam-integrate+ 0) (defconstant +beam-line+ 1) (defconstant +beam-walk+ 2) (defconstant +beam-plot+ 3))

(defisa beam :width 5 :state vector-beam :doc "a vector screen's beam: a stage, then ZERO, RAMP and BLANK")

(defmacro signed (file) `(sext 32 (reg ,file)))
(defmacro screen-x (at) "the screen's column of the beam's AT" `(+ (ash (reg w) -1) (ash ,at -6)))
(defmacro screen-y (at) "its row: the beam's up is the screen's" `(- (ash (reg h) -1) (ash ,at -6)))
(defmacro held (v size)
  "V held to half a screen of SIZE dots on either side of its centre"
  `(let ((half (ash (reg ,size) 5)) (value ,v))
     (declare (type s32 half value))
     (max (- half) (min value (- half 1)))))

(definsn beam zero "00 0 - -"
  (:doc "the integrators are held at 0: the beam is at the centre")
  (progn (set-reg x 0) (set-reg y 0) (set-reg keep 0)))

(definsn beam halt "00 1 1 -"
  (:doc "no ramp: the beam stays where it is")
  (set-reg keep 0))

(definsn beam move "00 1 0 b:1"
  (:doc "the ramp integrates the two DACs over DT cycles; unblanked with a Z above 0, the segment is drawn")
  (let* ((from-x (signed x)) (from-y (signed y))
         (nx (held (+ from-x (* (signed dac-x) (signed dt))) w))
         (ny (held (+ from-y (* (signed dac-y) (signed dt))) h))
         (z (reg z)))
    (declare (type s32 from-x from-y nx ny))
    (set-reg x0 (wrap 32 (screen-x from-x))) (set-reg y0 (wrap 32 (screen-y from-y)))
    (set-reg x1 (wrap 32 (screen-x nx))) (set-reg y1 (wrap 32 (screen-y ny)))
    (set-reg x (wrap 32 nx)) (set-reg y (wrap 32 ny))
    (set-reg bright (logand (min 255 (* z 2)) 255))
    (set-reg keep (if (and (= b 1) (> z 0)) 1 0))))

(definsn beam line "01 - - -"
  (:doc "the segment from X0, Y0 to X1, Y1: its lengths, directions and error")
  (let* ((ax (signed x0)) (ay (signed y0)) (bx (signed x1)) (by (signed y1))
         (across (abs (- bx ax))) (down (abs (- by ay))))
    (declare (type s32 ax ay bx by across down))
    (set-reg dx (wrap 32 across)) (set-reg dy (wrap 32 down))
    (set-reg sx (wrap 32 (if (< ax bx) 1 -1))) (set-reg sy (wrap 32 (if (< ay by) 1 -1)))
    (set-reg err (wrap 32 (- across down)))
    (set-reg px (reg x0)) (set-reg py (reg y0)) (set-reg done 0)))

(definsn beam walk "10 - - -"
  (:doc "one dot on, unless the dot is the end")
  (if (and (= (reg px) (reg x1)) (= (reg py) (reg y1)))
      (set-reg done 1)
      (let* ((e (signed err)) (twice (* e 2)) (across (signed dx)) (down (signed dy))
             (go-x (> twice (- down))) (go-y (< twice across)))
        (declare (type s32 e twice across down))
        (set-reg err (wrap 32 (+ (if go-x (- e down) e) (if go-y across 0))))
        (set-reg px (wrap 32 (+ (reg px) (if go-x (reg sx) 0))))
        (set-reg py (wrap 32 (+ (reg py) (if go-y (reg sy) 0)))))))

(definsn beam plot "11 - - -"
  (:doc "the phosphor keeps the brightest it was lit with")
  (let* ((at-x (signed px)) (at-y (signed py)))
    (declare (type s32 at-x at-y))
    (set-reg keep (if (and (>= at-x 0) (< at-x (reg w)) (>= at-y 0) (< at-y (reg h)) (> (reg bright) (reg cur))) 1 0))))

(define-executor beam-step beam)
