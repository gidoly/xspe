;;;; vector.lisp - the Vectrex's DACs and signals, and the 256x320 memory of its phosphor: the beam that they move is
;;;; src/isa/vecbeam.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Beam coordinates are kept in signed 16.8 fixed-point centered at (0, 0),
;;;; mapped onto the 256x320 framebuffer with screen center at (128, 160).
;;;; VIA signals:
;;;;   - DAC X = signed(Port A), DAC Y = latched when MUX=0 SEL=0, Z = latched when MUX=0 SEL=2
;;;;   - RAMP (Port B bit 7, active-low): 0 integrates (bx += dac_x * dt, by += dac_y * dt)
;;;;   - ZERO (CA2, active-low): 0 returns beam to (0, 0)
;;;;   - BLANK (CB2 / SR bit 7, active-low): 1 illuminates beam at intensity Z

(in-package :sys.vectrex)

(declaim (type s32 *beam-x* *beam-y* *dac-x* *dac-y*)
         (type u8 *dac-z* *beam-ramp* *beam-zero* *beam-blank*))

(defparameter *beam-x* 0)
(defparameter *beam-y* 0)
(defparameter *dac-x* 0)
(defparameter *dac-y* 0)
(defparameter *dac-z* 0)
(defparameter *beam-ramp* 1)  ; active-low: 1 = halted, 0 = integrating
(defparameter *beam-zero* 1)  ; active-low: 0 = zeroed at center
(defparameter *beam-blank* 0) ; active-low: 1 = unblanked (lit)

(defun vec-clear-fb ()
  "clear 256x320 phosphor intensity buffer"
  (dotimes (i (* +screen-w+ +screen-h+))
    (mem-write 8 (+ +fb+ i) 0))
  nil)

(defun vec-reset-beam ()
  (setq *beam-x* 0 *beam-y* 0 *dac-x* 0 *dac-y* 0 *dac-z* 0
        *beam-ramp* 1 *beam-zero* 1 *beam-blank* 0)
  (vec-clear-fb)
  nil)

(defvar *beam* (isa.vecbeam:make-vector-beam) "the registers of the beam's instructions")
(declaim (type isa.vecbeam:vector-beam *beam*))

(defun vec-beam (stage)
  "the instruction of STAGE with the signals as they are"
  (declare (type u32 stage))
  (isa.vecbeam:beam-step *beam* (logior (ash stage 3) (ash *beam-zero* 2) (ash *beam-ramp* 1) *beam-blank*))
  nil)

(defun vec-load-screen ()
  (let ((r *beam*))
    (setf (isa.vecbeam:vb-w r) +screen-w+ (isa.vecbeam:vb-h r) +screen-h+))
  nil)

(defun vec-draw ()
  "the segment of the registers into the phosphor: its set-up, then a dot and a step until the end, 640 at most"
  (let ((r *beam*))
    (setq *vec-draws* (wrap 64 (+ *vec-draws* 1)))
    (vec-load-screen)
    (vec-beam isa.vecbeam:+beam-line+)
    (dotimes (steps 640)
      (let* ((x (isa.vecbeam:vb-px r)) (y (isa.vecbeam:vb-py r))
             (inside (and (< x +screen-w+) (< y +screen-h+)))
             (off (if inside (+ +fb+ (* y +screen-w+) x) 0)))
        (declare (type u32 x y off))
        (setf (isa.vecbeam:vb-cur r) (if inside (mem-read 8 off) 255))
        (vec-beam isa.vecbeam:+beam-plot+)
        (when (= (isa.vecbeam:vb-keep r) 1) (mem-write 8 off (isa.vecbeam:vb-bright r))))
      (vec-beam isa.vecbeam:+beam-walk+)
      (when (= (isa.vecbeam:vb-done r) 1) (return))))
  nil)

(defun vec-draw-line (x0 y0 x1 y1 bright)
  "the segment (X0,Y0)-(X1,Y1) into the phosphor buffer"
  (declare (type s32 x0 y0 x1 y1) (type u8 bright))
  (when (= bright 0) (return-from vec-draw-line nil))
  (let ((r *beam*))
    (setf (isa.vecbeam:vb-x0 r) (wrap 32 x0) (isa.vecbeam:vb-y0 r) (wrap 32 y0)
          (isa.vecbeam:vb-x1 r) (wrap 32 x1) (isa.vecbeam:vb-y1 r) (wrap 32 y1) (isa.vecbeam:vb-bright r) bright))
  (vec-draw))

(defun vec-beam-step (dt)
  "the beam over DT 1.5 MHz cycles, the lit segment drawn"
  (declare (type u32 dt))
  (let ((r *beam*))
    (vec-load-screen)
    (setf (isa.vecbeam:vb-x r) (wrap 32 *beam-x*) (isa.vecbeam:vb-y r) (wrap 32 *beam-y*)
          (isa.vecbeam:vb-dac-x r) (wrap 32 *dac-x*) (isa.vecbeam:vb-dac-y r) (wrap 32 *dac-y*)
          (isa.vecbeam:vb-z r) *dac-z* (isa.vecbeam:vb-dt r) dt)
    (vec-beam isa.vecbeam:+beam-integrate+)
    (setq *beam-x* (sext 32 (isa.vecbeam:vb-x r)) *beam-y* (sext 32 (isa.vecbeam:vb-y r)))
    (when (= (isa.vecbeam:vb-keep r) 1) (vec-draw)))
  nil)

(defun vec-pixel (x y)
  "24-bit phosphor-white RGB pixel at (X, Y) in 256x320 Vectrex display"
  (declare (type u32 x y))
  (if (and (< x +screen-w+) (< y +screen-h+))
      (let ((p (mem-read 8 (+ +fb+ (* y +screen-w+) x))))
        (declare (type u8 p))
        (if (= p 0) 0
            (logior (ash p 16) (ash p 8) p)))
      0))
