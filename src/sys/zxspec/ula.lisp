;;;; ula.lisp - ZX Spectrum 48K ULA: what each line of the 320x240 picture sees, and 1-bit EAR beeper audio.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A pixel is src/isa/zxula/pixel.lisp's.

(in-package :sys.zxspec)

;; The beeper swings 0.7 of the host's full scale about 0: the EAR bit is 0 or 7 tenths, less 0.35.
(define-machine-sound ula-audio
  (:clock +cpu-hz+)
  (:chips (ear :level (if (= *ula-ear* 1) 7 0)))
  (:frames 48000)
  (:full 10 -0.35))

(defun ula-power-on ()
  "reset ULA border, beeper and 48 kHz resampler"
  (setq *ula-border* 7 *ula-ear* 0 *ula-mic* 0)
  (ula-audio-power-on)
  nil)

;; A line's registers are kept as it begins, and the bytes that it reads of the 16 KiB from 4000h (LIB:DEFINE-PICTURE-ROWS):
;; its 32 of the bitmap and the 32 of its row of cells. The bus map (mem.lisp) marks the pages that are written.
(declaim (type (simple-array u8 (64)) *vram-marks*) (type u32 *ula-py*))
(defvar *vram-marks* (make-array 64 :element-type 'u8 :initial-element 0))    ; a page of 256 bytes was written
(defparameter *ula-py* 0 "the line's place in the paper: 192 or more is border")
(define-run-variables *vram-marks* *ula-py*)

(define-picture-rows zx-rows
  :isa isa.zxula:screen :step isa.zxula:screen-step :state (isa.zxula:make-screen)
  :size (320 240) :x isa.zxula::x :y isa.zxula::y :colour isa.zxula::rgb
  :program (4 k (isa.zxula:screen-insn k))
  :values ((isa.zxula::border *ula-border*) (isa.zxula::flash (isa.zxula:zx-flash *frames*)))
  :memories ((isa.zxula::memory 16384 i (if (< i isa.zxula:+screen-bytes+) (mem-read 8 (+ +ram+ #x4000 i)) 0)
                                 :page 256 :marks *vram-marks*
                                 :seen (p (and (< *ula-py* 192)
                                               (or (= p (logior (ash (logand *ula-py* #xC0) -3) (logand *ula-py* 7)))
                                                   (= p (+ 24 (ash *ula-py* -6)))))))))

(defun ula-render-line (scanline)
  "PAL scanline SCANLINE (0..311) begins: a line of the 320x240 picture when visible (40..279), the first of them first"
  (declare (type u16 scanline))
  (when (and (>= scanline +first-vis-line+)
             (< scanline (+ +first-vis-line+ +screen-h+)))
    (let ((y (- scanline +first-vis-line+)))
      (declare (type u32 y))
      (setq *ula-py* (wrap 32 (- y +border-y+)))
      (zx-rows-line y)))
  nil)
