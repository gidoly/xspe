;;;; vdp.lisp - Sega 315-5124 VDP Mode 4 (256x192, 64-colour CRAM, scrolling tiles, 64 sprites).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.sms)

(declaim (type (simple-array u8 (16384)) *vdp-vram*)
         (type (simple-array u8 (32)) *vdp-cram*)
         (type (simple-array u8 (16)) *vdp-regs*)
         (type (simple-array u8 (64)) *vdp-vram-marks*)
         (type (simple-array u8 (1)) *vdp-cram-marks*)
         (type u16 *vdp-addr*)
         (type u8 *vdp-code* *vdp-latch* *vdp-second* *vdp-buf*
               *vdp-status* *vdp-line-irq* *vdp-line-cnt*))

(defparameter *vdp-vram* (make-array 16384 :element-type 'u8 :initial-element 0))
(defparameter *vdp-cram* (make-array 32 :element-type 'u8 :initial-element 0))
(defparameter *vdp-regs* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *vdp-vram-marks* (make-array 64 :element-type 'u8 :initial-element 1) "1: these 256 bytes were written since a line saw them")
(defparameter *vdp-cram-marks* (make-array 1 :element-type 'u8 :initial-element 1))
(define-run-variables *vdp-vram-marks* *vdp-cram-marks*)

(defparameter *vdp-addr* 0)
(defparameter *vdp-code* 0)
(defparameter *vdp-latch* 0)
(defparameter *vdp-second* 0)
(defparameter *vdp-buf* 0)
(defparameter *vdp-status* 0)
(defparameter *vdp-line-irq* 0)
(defparameter *vdp-line-cnt* #xFF)

;; the registers that the control port's second byte writes (code 2)
(defdevice vdp-regs :size 16 :width 8)
(defdevreg vdp-regs mode-1        0 :place (aref *vdp-regs* 0) :reset #x04) ; mode 4
(defdevreg vdp-regs mode-2        1 :place (aref *vdp-regs* 1))
(defdevreg vdp-regs name-table    2 :place (aref *vdp-regs* 2) :reset #x0E) ; 3800h
(defdevreg vdp-regs reg-3         3 :place (aref *vdp-regs* 3))
(defdevreg vdp-regs reg-4         4 :place (aref *vdp-regs* 4))
(defdevreg vdp-regs sprite-table  5 :place (aref *vdp-regs* 5) :reset #x7E) ; 3F00h
(defdevreg vdp-regs sprite-tiles  6 :place (aref *vdp-regs* 6))
(defdevreg vdp-regs backdrop      7 :place (aref *vdp-regs* 7))
(defdevreg vdp-regs hscroll       8 :place (aref *vdp-regs* 8))
(defdevreg vdp-regs vscroll       9 :place (aref *vdp-regs* 9))
(defdevreg vdp-regs line-count   10 :place (aref *vdp-regs* 10) :reset #xFF)
(defdevreg vdp-regs reg-11       11 :place (aref *vdp-regs* 11))
(defdevreg vdp-regs reg-12       12 :place (aref *vdp-regs* 12))
(defdevreg vdp-regs reg-13       13 :place (aref *vdp-regs* 13))
(defdevreg vdp-regs reg-14       14 :place (aref *vdp-regs* 14))
(defdevreg vdp-regs reg-15       15 :place (aref *vdp-regs* 15))
(define-device-access vdp-regs)

(defun vdp-reset ()
  "the VDP's VRAM, CRAM, registers and interrupts as at power-on"
  (dotimes (i 16384) (setf (aref *vdp-vram* i) 0))
  (dotimes (i 32) (setf (aref *vdp-cram* i) 0))
  (dotimes (i 16) (setf (aref *vdp-regs* i) 0))
  (dotimes (i 64) (setf (aref *vdp-vram-marks* i) 1))
  (setf (aref *vdp-cram-marks* 0) 1)
  (vdp-regs-registers-reset)
  (setq *vdp-addr* 0 *vdp-code* 0 *vdp-latch* 0 *vdp-second* 0
        *vdp-buf* 0 *vdp-status* 0 *vdp-line-irq* 0 *vdp-line-cnt* #xFF)
  nil)

(defun vdp-cram-rgb (idx)
  "convert 6-bit SMS CRAM entry (00BBGGRR) to 24-bit 0xRRGGBB"
  (declare (type u8 idx))
  (let* ((c (aref *vdp-cram* (logand idx #x1F)))
         (r (* (logand c 3) 85))
         (g (* (logand (ash c -2) 3) 85))
         (b (* (logand (ash c -4) 3) 85)))
    (declare (type u8 c r g b))
    (logior (ash (the u32 r) 16) (ash (the u32 g) 8) b)))

(defun vdp-write-ctrl (v)
  "write byte V to VDP control port (BFh)"
  (declare (type u8 v))
  (if (= *vdp-second* 0)
      (setq *vdp-latch* v *vdp-second* 1)
      (let ((code (logand (ash v -6) 3))
            (addr (logior *vdp-latch* (ash (logand v #x3F) 8))))
        (declare (type u8 code) (type u16 addr))
        (setq *vdp-second* 0 *vdp-code* code *vdp-addr* addr)
        (cond
          ((= code 0)
           (setq *vdp-buf* (aref *vdp-vram* (logand addr #x3FFF))
                 *vdp-addr* (logand (+ addr 1) #x3FFF)))
          ((= code 2)
           (let ((reg (logand v #x0F)))
             (declare (type u8 reg))
             (vdp-regs-write reg *vdp-latch*))))))
  nil)

(defun vdp-write-data (v)
  "write byte V to VDP data port (BEh): VRAM (codes 0..2) or 32-byte CRAM (code 3)"
  (declare (type u8 v))
  (setq *vdp-second* 0 *vdp-buf* v)
  (if (= *vdp-code* 3)
      (progn (setf (aref *vdp-cram* (logand *vdp-addr* #x1F)) (logand v #x3F))
             (mark-picture-page *vdp-cram-marks* 32 0))
      (let ((at (logand *vdp-addr* #x3FFF)))
        (setf (aref *vdp-vram* at) v)
        (mark-picture-page *vdp-vram-marks* 256 at)))
  (setq *vdp-addr* (logand (+ *vdp-addr* 1) #x3FFF))
  nil)

(defun vdp-read-data ()
  "read buffered VRAM byte from VDP data port (BEh) and prefetch next"
  (setq *vdp-second* 0)
  (let ((out *vdp-buf*))
    (declare (type u8 out))
    (setq *vdp-buf* (aref *vdp-vram* (logand *vdp-addr* #x3FFF))
          *vdp-addr* (logand (+ *vdp-addr* 1) #x3FFF))
    out))

(defun vdp-read-status ()
  "read VDP status register (BFh) and clear pending VBlank/Line IRQ flags"
  (let ((s *vdp-status*))
    (declare (type u8 s))
    (setq *vdp-second* 0 *vdp-status* 0 *vdp-line-irq* 0)
    s))

(defun vdp-irq-p ()
  "1 when an enabled VBlank or Line Counter interrupt is pending"
  (if (or (and (logbitp 7 *vdp-status*) (logbitp 5 (aref *vdp-regs* 1)))
          (and (= *vdp-line-irq* 1) (logbitp 4 (aref *vdp-regs* 0))))
      1
      0))

;; the picture is ISA.SEGAVDP:MODE4 (src/isa/segavdp); a line is what the registers and the memories have as it begins
(define-layer-rows vdp isa.segavdp:mode4
  (vram i (aref *vdp-vram* i) :page 256 :marks *vdp-vram-marks*)
  (r i (aref *vdp-regs* i))
  (colours i (vdp-cram-rgb i) :page 32 :marks *vdp-cram-marks*)
  (overflow n (setq *vdp-status* (logior *vdp-status* #x40))))
