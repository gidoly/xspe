;;;; video.lisp - Apple II 280x192 Text, Lo-Res, Hi-Res and Mixed picture, a line as the beam goes down.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What a pixel is, is in src/isa/apple2video; here are the soft switches, the memory the lines read and the lines'
;;;; order. A line sees memory as it is when the line is drawn: writes mark their pages.

(in-package :sys.apple2)

(declaim (type u8 *sw-text* *sw-mixed* *sw-page2* *sw-hires*)
         (type (simple-array u8 (256)) *vram-marks*)
         (type u32 *a2-kind* *a2-seen*))

(defparameter *sw-text* 1)
(defparameter *sw-mixed* 0)
(defparameter *sw-page2* 0)
(defparameter *sw-hires* 0)
(defvar *vram-marks* (make-array 256 :element-type 'u8 :initial-element 0) "a page of memory was written")
(define-run-variables *vram-marks*)
(defparameter *a2-kind* 0 "the kind of the line that begins")
(defparameter *a2-seen* 0 "the page of memory it reads")

(define-picture-rows a2-rows
  :isa isa.apple2video:screen :step isa.apple2video:screen-step :state (isa.apple2video:make-screen)
  :size (280 192) :x isa.apple2video::x :y isa.apple2video::y :colour isa.apple2video::rgb
  :program (3 k (isa.apple2video:screen-insn k *a2-kind*))
  :values ((isa.apple2video::page *sw-page2*) (isa.apple2video::flash (isa.apple2video:screen-phase *frames*)))
  :memories ((isa.apple2video::memory 65536 i (mem-read 8 (+ +ram+ i)) :page 256 :marks *vram-marks* :seen (p (= p *a2-seen*)))
             (isa.apple2video::chargen 512 i (isa.apple2video:screen-glyph (ash i -3) (logand i 7)))
             (isa.apple2video::palette 32 i (isa.apple2video:screen-colour i))))

(defun a2-video-reset ()
  (setq *sw-text* 1 *sw-mixed* 0 *sw-page2* 0 *sw-hires* 0)
  nil)

(defun a2-render-line (y)
  "line Y of the picture begins: line 0 first, then in their order"
  (declare (type u32 y))
  (when (< y +screen-h+)
    (setq *a2-kind* (isa.apple2video:screen-kind *sw-text* *sw-mixed* *sw-hires* y)
          *a2-seen* (wrap 32 (ash (isa.apple2video:screen-line-address *a2-kind* *sw-page2* y) -8)))
    (a2-rows-line y))
  nil)

(defun a2-pixel (x y)
  (declare (type u32 x y))
  (if (and (< x +screen-w+) (< y +screen-h+))
      (a2-rows-pixel x y)
      0))
