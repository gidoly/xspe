;;;; vula.lisp - BBC Micro Video ULA (FE20h/FE21h) 16-entry palette & 640x256 renderer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.bbcmicro)

(declaim (type (simple-array u8 (16)) *vula-pal*)
         (type (simple-array u8 (128)) *vram-marks* *vram-seen*)
         (type (simple-array u8 (1)) *pen-marks*)
         (type u8 *vula-ctrl*))

(defparameter *vula-pal* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *vula-ctrl* #xD8)         ; Mode 1 default: 16 MHz clock, 40 chars/line (320x256 4-col)

(defun vula-reset ()
  (setq *vula-ctrl* #xD8)
  (dotimes (i 16) (setf (aref *vula-pal* i) (logand i 7)))
  ;; Default 4-colour Mode 1 palette: 0=Black, 1=Red, 2=Yellow, 3=White
  (setf (aref *vula-pal* 0) 0 (aref *vula-pal* 2) 1
        (aref *vula-pal* 8) 3 (aref *vula-pal* 10) 7)
  nil)

(defun vula-write (reg v)
  "write Video ULA control (REG=0, FE20h) or palette (REG=1, FE21h)"
  (declare (type u8 reg v))
  (if (= (logand reg 1) 0)
      (setq *vula-ctrl* v)
      (let ((logical (ash v -4))
            (phys (logxor (logand v #x07) #x07)))
        (declare (type u8 logical phys))
        (setf (aref *vula-pal* logical) phys)
        (mark-picture-page *pen-marks* 16 0)))
  nil)

(defun vula-screen-wrap-size ()
  "decode IC32 bits 5..4 hardware scroll wrap-around size (20K/16K/10K/8K)"
  (case (logand (ash *ic32* -4) 3)
    (0 #x2800) ; 10 KiB (Mode 4/5)
    (1 #x2000) ; 8 KiB
    (2 #x5000) ; 20 KiB (Mode 0/1/2)
    (t #x4000))) ; 16 KiB

;; the picture: a pixel is src/isa/bbcvula's; a line sees pens and memory as they are when it is drawn
(defvar *vram-marks* (make-array 128 :element-type 'u8 :initial-element 0) "a page of main memory was written")
(defvar *vram-seen* (make-array 128 :element-type 'u8 :initial-element 0) "the pages that the line that begins reads")
(defvar *pen-marks* (make-array 1 :element-type 'u8 :initial-element 0) "a pen was written")
(define-run-variables *vram-marks* *vram-seen* *pen-marks*)

(define-picture-rows bbc-rows
  :isa isa.bbcvula:screen :step isa.bbcvula:screen-step :state (isa.bbcvula:make-screen)
  :size (640 256) :x isa.bbcvula::x :y isa.bbcvula::y :colour isa.bbcvula::rgb
  :program (4 k (isa.bbcvula:screen-insn k (isa.bbcvula:screen-class *vula-ctrl*)))
  :values ((isa.bbcvula::shown (crtc-disp-p)) (isa.bbcvula::hdisp (min 80 (crtc-hdisp)))
           (isa.bbcvula::ma (logand *crtc-ma* #x3FFF)) (isa.bbcvula::ra (logand *crtc-ra* 7))
           (isa.bbcvula::wrap (vula-screen-wrap-size)))
  :memories ((isa.bbcvula::memory 32768 i (mem-read 8 (+ +ram+ i)) :page 256 :marks *vram-marks*
                                  :seen (p (= (aref *vram-seen* p) 1)))
             (isa.bbcvula::pens 16 i (aref *vula-pal* i) :page 16 :marks *pen-marks*
                             :copies 256)                            ; a program may change pens on every line
             (isa.bbcvula::palette 8 i (isa.bbcvula:screen-colour i))))

(defun vula-seen ()
  "mark the pages that the line reads, by the CRTC as it is"
  (dotimes (p 128) (setf (aref *vram-seen* p) 0))
  (when (= (crtc-disp-p) 1)
    (let ((ma (logand *crtc-ma* #x3FFF)) (ra (logand *crtc-ra* 7)) (wrap (vula-screen-wrap-size))
          (columns (min (min 80 (crtc-hdisp)) (if (logbitp 4 *vula-ctrl*) 80 40))))
      (declare (type u32 ma ra wrap columns))
      (dotimes (col columns)
        (setf (aref *vram-seen* (ash (isa.bbcvula:screen-address ma col ra wrap) -8)) 1))))
  nil)

(defun vula-render-line (y)
  "scanline Y (0..255) begins, from the CRTC's address and row: line 0 first, then in their order"
  (declare (type u32 y))
  (when (< y +screen-h+)
    (vula-seen)
    (bbc-rows-line y))
  nil)

(defun vula-pixel (x y)
  (declare (type u32 x y))
  (if (and (< x +screen-w+) (< y +screen-h+))
      (bbc-rows-pixel x y)
      0))
