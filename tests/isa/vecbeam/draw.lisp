;;;; draw.lisp - the Vectrex's beam by its instructions (src/isa/vecbeam) against the same drawn by hand (before.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Random places, DACs, Z, signals and step lengths, and segments past the screen's edges, on a phosphor of random bytes.
;;;; After each the phosphor, the beam's place and the count of segments have to be the same.

(in-package :sys.vectrex)

(declaim (type u64 *seed*))
(defparameter *seed* #x9E3779B97F4A7C15)
(defun rnd (n)
  (declare (type u32 n))
  (let ((x *seed*))
    (declare (type u64 x))
    (setq x (logxor x (wrap 64 (ash x 13))) x (logxor x (ash x -7)) x (logxor x (wrap 64 (ash x 17))) *seed* x)
    (wrap 32 (mod (ash x -20) n))))

(defun mix (i)
  "what stands at the phosphor's byte I before a case: a mix of all of I's bits"
  (declare (type u32 i))
  (let ((x (wrap 64 (* (+ i 1) #x9E3779B97F4A7C15))))
    (declare (type u64 x))
    (setq x (logxor x (ash x -29)) x (wrap 64 (* x #xBF58476D1CE4E5B9)))
    (logand (ash x -40) 255)))

(defun at (x y) (declare (type u32 x y)) (+ +fb+ (* y +screen-w+) x))

(declaim (type (simple-array u8 (81920)) *hand*))
(defvar *hand* (make-array 81920 :element-type 'u8 :initial-element 0))

(defun place (half) "a beam coordinate, mostly near the edges" (declare (type s32 half))
  (the s32 (case (rnd 4) (0 (- (rnd 40) 20 half)) (1 (+ half (- (rnd 40) 20))) (2 (- (rnd 200) 100)) (t (- (rnd (* 2 half)) half)))))

(defun same-phosphor (x0 y0 x1 y1)
  "true: the phosphor is the hand's in the box around the segment's ends and one dot more, which holds every dot a walk can make"
  (declare (type s32 x0 y0 x1 y1))
  (let ((ax (max 0 (- (min x0 x1) 1))) (bx (min (- +screen-w+ 1) (+ (max x0 x1) 1)))
        (ay (max 0 (- (min y0 y1) 1))) (by (min (- +screen-h+ 1) (+ (max y0 y1) 1))))
    (declare (type s32 ax bx ay by))
    (loop for y from ay to by do
      (loop for x from ax to bx do
        (unless (= (mem-read 8 (at x y)) (aref *hand* (+ (* y +screen-w+) x))) (return-from same-phosphor nil))))
    t))

(defun fill-box (x0 y0 x1 y1)
  (declare (type s32 x0 y0 x1 y1))
  (loop for y from (max 0 (- (min y0 y1) 1)) to (min (- +screen-h+ 1) (+ (max y0 y1) 1)) do
    (loop for x from (max 0 (- (min x0 x1) 1)) to (min (- +screen-w+ 1) (+ (max x0 x1) 1)) do
      (mem-write 8 (at x y) (mix (+ (* y +screen-w+) x)))))
  nil)

(defun keep-box (x0 y0 x1 y1)
  (declare (type s32 x0 y0 x1 y1))
  (loop for y from (max 0 (- (min y0 y1) 1)) to (min (- +screen-h+ 1) (+ (max y0 y1) 1)) do
    (loop for x from (max 0 (- (min x0 x1) 1)) to (min (- +screen-w+ 1) (+ (max x0 x1) 1)) do
      (setf (aref *hand* (+ (* y +screen-w+) x)) (mem-read 8 (at x y)))))
  nil)

(defun beam-case ()
  "a step of the beam both ways -> 1 where something differs"
  (let* ((x (place 8192)) (y (place 10240))
         (dx (- (rnd 256) 128)) (dy (- (rnd 256) 128))
         (z (case (rnd 4) (0 0) (1 1) (2 (+ 126 (rnd 2))) (t (rnd 128))))
         (zero (if (= (rnd 8) 0) 0 1)) (ramp (if (= (rnd 4) 0) 1 0)) (blank (if (= (rnd 4) 0) 0 1))
         (dt (case (rnd 4) (0 0) (1 (rnd 4)) (2 (rnd 40)) (t (rnd 200))))
         (nx (hand-clamp (+ x (* dx dt)) -8192 8191)) (ny (hand-clamp (+ y (* dy dt)) -10240 10239))
         (x0 (hand-screen-x x)) (y0 (hand-screen-y y)) (x1 (hand-screen-x nx)) (y1 (hand-screen-y ny))
         (hx 0) (hy 0) (draws 0) (hand-draws 0))
    (declare (type s32 x y dx dy nx ny x0 y0 x1 y1 hx hy) (type u32 dt) (type u8 z zero ramp blank) (type u64 draws hand-draws))
    (fill-box x0 y0 x1 y1)
    (setq *beam-x* x *beam-y* y *dac-x* dx *dac-y* dy *dac-z* z *beam-zero* zero *beam-ramp* ramp *beam-blank* blank *vec-draws* 0)
    (hand-beam-step dt)
    (setq hx *beam-x* hy *beam-y* hand-draws *vec-draws*)
    (keep-box x0 y0 x1 y1)
    (fill-box x0 y0 x1 y1)
    (setq *beam-x* x *beam-y* y *vec-draws* 0)
    (vec-beam-step dt)
    (setq draws *vec-draws*)
    (if (and (= *beam-x* hx) (= *beam-y* hy) (= draws hand-draws) (same-phosphor x0 y0 x1 y1)) 0 1)))

(defun line-case ()
  "a segment both ways, its ends up to 40 dots past the screen -> 1 where something differs"
  (let* ((x0 (- (rnd 80) 40)) (y0 (- (rnd 80) 40))
         (x1 (case (rnd 3) (0 x0) (1 (+ x0 (- (rnd 60) 30))) (t (- (rnd 340) 40))))
         (y1 (case (rnd 3) (0 y0) (1 (+ y0 (- (rnd 60) 30))) (t (- (rnd 400) 40))))
         (bright (case (rnd 4) (0 0) (1 255) (t (rnd 256))))
         (far (= (rnd 4) 0))
         (hand-draws 0))
    (declare (type s32 x0 y0 x1 y1) (type u8 bright) (type boolean far) (type u64 hand-draws))
    (when far (setq x0 (+ x0 (- +screen-w+ 20)) x1 (+ x1 (- +screen-w+ 20)) y0 (+ y0 (- +screen-h+ 20)) y1 (+ y1 (- +screen-h+ 20))))
    (fill-box x0 y0 x1 y1)
    (setq *vec-draws* 0)
    (hand-draw-line x0 y0 x1 y1 bright)
    (setq hand-draws *vec-draws*)
    (keep-box x0 y0 x1 y1)
    (fill-box x0 y0 x1 y1)
    (setq *vec-draws* 0)
    (vec-draw-line x0 y0 x1 y1 bright)
    (if (and (= *vec-draws* hand-draws) (same-phosphor x0 y0 x1 y1)) 0 1)))

(defun long-case ()
  "a segment longer than the walk's 640 dots: both stop there"
  (let ((bad 0))
    (declare (type u32 bad))
    (fill-box 0 0 255 319)
    (hand-draw-line 0 0 700 100 9)
    (keep-box 0 0 255 319)
    (fill-box 0 0 255 319)
    (vec-draw-line 0 0 700 100 9)
    (unless (same-phosphor 0 0 255 319) (setq bad 1))
    (fill-box 0 0 255 319)
    (hand-draw-line -600 10 200 10 200)
    (keep-box 0 0 255 319)
    (fill-box 0 0 255 319)
    (vec-draw-line -600 10 200 10 200)
    (unless (same-phosphor 0 0 255 319) (setq bad (+ bad 1)))
    bad))

(defun both-ways (n)
  (declare (type u32 n))
  (let ((beams 0) (lines 0))
    (declare (type u32 beams lines))
    (dotimes (i n) (setq beams (+ beams (beam-case))))
    (dotimes (i n) (setq lines (+ lines (line-case))))
    (format t "~D steps: ~D differ; ~D segments: ~D differ; past 640 dots: ~D differ~%" n beams n lines (long-case))
    nil))

(both-ways 800)
