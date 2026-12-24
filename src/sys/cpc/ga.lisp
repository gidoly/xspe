;;;; ga.lisp - Amstrad CPC Gate Array: 27-colour hardware palette, Modes 0/1/2
;;;;           640x200 scanout, 52-line HSync IRQ divider and RAM/ROM banking.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.cpc)

(declaim (type (simple-array u8 (17)) *ga-ink*)
         (type (simple-array u8 (256)) *vram-marks*)
         (type (simple-array u8 (1)) *ink-marks*)
         (type u32 *cpc-block* *cpc-shown*)
         (type u8 *ga-pen* *ga-irq-cnt* *ga-irq-req* *ga-prev-vsync*))

(defparameter *ga-ink* (make-array 17 :element-type 'u8 :initial-element #x14))

(defparameter *ga-pen* 0)
(defparameter *ga-irq-cnt* 0)
(defparameter *ga-irq-req* 0)
(defparameter *ga-prev-vsync* 0)

;; the picture: a pixel is src/isa/cpcga's; a line sees inks and memory as they are when it is drawn
(defvar *vram-marks* (make-array 256 :element-type 'u8 :initial-element 0) "a page of the base 64 KiB was written")
(defvar *ink-marks* (make-array 1 :element-type 'u8 :initial-element 0) "an ink was written")
(defparameter *cpc-block* 0 "the 2 KiB that the line that begins reads")
(defparameter *cpc-shown* 0 "1: the line that begins shows characters")
(define-run-variables *vram-marks* *ink-marks* *cpc-block* *cpc-shown*)

(define-picture-rows cpc-rows
  :isa isa.cpcga:screen :step isa.cpcga:screen-step :state (isa.cpcga:make-screen)
  :size (640 200) :x isa.cpcga::x :y isa.cpcga::y :colour isa.cpcga::rgb
  :program (5 k (isa.cpcga:screen-insn k (logand *ga-rmr* 3)))
  :values ((isa.cpcga::shown (crtc-disp-p)) (isa.cpcga::hdisp (min 40 (crtc-hdisp))) (isa.cpcga::ma (logand *crtc-ma* #x3FFF))
           (isa.cpcga::ra (logand *crtc-ra* 7)))
  :memories ((isa.cpcga::memory 65536 i (mem-read 8 (+ +ram+ i)) :page 256 :marks *vram-marks*
                                :seen (p (and (= *cpc-shown* 1) (= (logand p #xF8) (ash *cpc-block* -8)))))
             (isa.cpcga::inks 32 i (if (< i 17) (aref *ga-ink* i) 0) :page 32 :marks *ink-marks*
                              :copies 200)                          ; a program may change inks on every line
             (isa.cpcga::palette 32 i (isa.cpcga:screen-colour i))))

(defun ga-reset ()
  "reset Gate Array pens, mode/ROM config, RAM banking and 52-line IRQ divider"
  (dotimes (i 17) (setf (aref *ga-ink* i) #x14)) ; default black
  (setf (aref *ga-ink* 0) #x04           ; blue paper
        (aref *ga-ink* 1) #x0A           ; bright yellow ink
        (aref *ga-ink* 2) #x13           ; bright cyan
        (aref *ga-ink* 3) #x0C           ; bright red
        (aref *ga-ink* 16) #x04)         ; blue border
  (setq *ga-pen* 0 *ga-rmr* #x01 *ga-mmr* 0
        *ga-irq-cnt* 0 *ga-irq-req* 0 *ga-prev-vsync* 0)
  nil)

;; bits 7..6 of the byte written to 7Fxx say which of the four it is for (GA-WRITE)
(defdevice ga-reg :size 4 :width 8)
(defdevreg ga-reg pen  0 :access :wo :keep 0 :write ((setq *ga-pen* (if (logbitp 4 v) 16 (logand v #x0F)))))
(defdevreg ga-reg ink  1 :access :wo :keep #x1F :place (aref *ga-ink* *ga-pen*)
  :write ((mark-picture-page *ink-marks* 32 0)))
;; reset: mode 1 (320x200, 4 colours), ROMs enabled
(defdevreg ga-reg rmr  2 :access :wo :var *ga-rmr* :reset #x01 :keep #x0F
  :write ((when (logbitp 4 v) (setq *ga-irq-cnt* 0))))
(defdevreg ga-reg mmr  3 :access :wo :var *ga-mmr* :keep #x3F) ; RAM banking: 0 is the linear 64 KiB
(define-device-access ga-reg)

(defun ga-write (v)
  "write byte V to Gate Array (I/O 7Fxx): bits 7..6 select Pen/Ink/Mode-ROM/RAM-bank"
  (declare (type u8 v))
  (ga-reg-write (ash v -6) v))

(defun ga-tick-line ()
  "advance Gate Array 52-line HSync interrupt divider by one scanline"
  (let ((vs (crtc-vsync-p)))
    (declare (type u8 vs))
    (setq *ga-irq-cnt* (+ *ga-irq-cnt* 1))
    (when (>= *ga-irq-cnt* 52)
      (setq *ga-irq-cnt* 0 *ga-irq-req* 1))
    ;; Falling/leading VSync synchronization (standard CPC 2-line delay simplified cleanly)
    (when (and (= *ga-prev-vsync* 0) (= vs 1))
      (when (>= *ga-irq-cnt* 32)
        (setq *ga-irq-req* 1))
      (setq *ga-irq-cnt* 0))
    (setq *ga-prev-vsync* vs))
  nil)

(defun ga-render-line (y)
  "display line Y (0..199) begins, from the CRTC's address and row: line 0 first, then in their order"
  (declare (type u32 y))
  (when (< y +screen-h+)
    (setq *cpc-shown* (crtc-disp-p)
          *cpc-block* (isa.cpcga:screen-block *crtc-ma* (logand *crtc-ra* 7)))
    (cpc-rows-line y))
  nil)

(defun ga-pixel (x y)
  (declare (type u32 x y))
  (if (and (< x +screen-w+) (< y +screen-h+))
      (cpc-rows-pixel x y)
      0))
