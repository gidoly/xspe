;;;; tms9918.lisp - Texas Instruments TMS9918A / TMS9928A Video Display Processor.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Shared VDP used by MSX1, ColecoVision, SG-1000/SC-3000, TI-99/4A and other
;;;; classic Z80/9900 systems:
;;;; - 16 KiB private VRAM, auto-incrementing 14-bit address pointer, 2-byte
;;;;   control/address latch and read-ahead buffer;
;;;; - 8 write-only registers (R0..R7) and status register (bit 7 = F frame flag,
;;;;   bit 6 = 5S fifth sprite on a scanline, bit 5 = C sprite collision, bits
;;;;   4..0 = fifth sprite index);
;;;; - Graphics I (Mode 0), Text (Mode 1, 40x24), Graphics II (Mode 2, 3-third
;;;;   bitmap/tile), and Multicolor (Mode 3, 64x48);
;;;; - 32 hardware sprites (8x8 or 16x16, 1x or 2x magnified, early clock,
;;;;   4-sprites-per-scanline limit, Y = D0h terminator).
;;;;
;;;; The picture's rules are src/isa/tms9918a/pixel.lisp. What a line saw of the registers and the memory is kept as it begins, and
;;;; the 256x192 picture is made from that (LIB:DEFINE-LAYER-ROWS), by the processor or by a graphics chip.

(in-package :dev.video.tms9918)

(defconstant +tms-w+ 256)
(defconstant +tms-h+ 192)

(declaim (type (simple-array u8 (16384)) *tms-vram*)
         (type (simple-array u8 (8)) *tms-regs*)
         (type (simple-array u32 (16)) *tms-palette*)
         (type u16 *tms-addr*)
         (type u8 *tms-latch* *tms-latch-hi* *tms-read-buf* *tms-status*))

(defparameter *tms-vram* (make-array 16384 :element-type 'u8 :initial-element 0))
(defparameter *tms-regs* (make-array 8 :element-type 'u8 :initial-element 0))
(defparameter *tms-addr* 0)
(defparameter *tms-latch* 0)
(defparameter *tms-latch-hi* 0)
(defparameter *tms-read-buf* 0)
(defparameter *tms-status* 0)

;; TMS9918A 16-colour palette (#x00RRGGBB)
(defparameter *tms-palette*
  (make-array 16 :element-type 'u32
              :initial-contents '(#x000000 #x000000 #x21C842 #x5EDC78
                                  #x5455ED #x7D76FC #xD4524D #x42EBF5
                                  #xFC5554 #xFF7978 #xD4C154 #xE6CE80
                                  #x21B03B #xC95BBA #xCCCCCC #xFFFFFF)))

(declaim (type (simple-array u8 (64)) *tms-marks*))
(defvar *tms-marks* (make-array 64 :element-type 'u8 :initial-element 0))      ; a page of 256 bytes was written
(define-run-variables *tms-marks*)

(defun tms-reset ()
  "reset TMS9918A registers, VRAM and status"
  (dotimes (i 16384) (setf (aref *tms-vram* i) 0))
  (dotimes (i 8) (setf (aref *tms-regs* i) 0))
  (setq *tms-addr* 0 *tms-latch* 0 *tms-latch-hi* 0
        *tms-read-buf* 0 *tms-status* 0)
  nil)

(defun tms-read-data ()
  "read VRAM data port (port 0): return read-ahead buffer, fetch next byte, increment address"
  (let ((v *tms-read-buf*))
    (declare (type u8 v))
    (setq *tms-read-buf* (aref *tms-vram* (logand *tms-addr* #x3FFF))
          *tms-addr* (logand (+ *tms-addr* 1) #x3FFF)
          *tms-latch-hi* 0)
    v))

(defun tms-write-data (v)
  "write VRAM data port (port 0): store V at VRAM[*tms-addr*], update read-ahead, increment address"
  (declare (type u8 v))
  (setf (aref *tms-vram* (logand *tms-addr* #x3FFF)) v)
  (mark-picture-page *tms-marks* 256 (logand *tms-addr* #x3FFF))
  (setq *tms-read-buf* v
        *tms-addr* (logand (+ *tms-addr* 1) #x3FFF)
        *tms-latch-hi* 0)
  nil)

(defun tms-read-status ()
  "read VDP status port (port 1): return status and clear F, 5S, C flags and write latch"
  (let ((s *tms-status*))
    (declare (type u8 s))
    (setq *tms-status* (logand s #x1F)
          *tms-latch-hi* 0)
    s))

(defun tms-write-ctrl (v)
  "write VDP control port (port 1): 2-byte address setup or register write"
  (declare (type u8 v))
  (if (= *tms-latch-hi* 0)
      (setq *tms-latch* v *tms-latch-hi* 1)
      (progn
        (setq *tms-latch-hi* 0)
        (if (= (logand v #xC0) #x80)
            (setf (aref *tms-regs* (logand v 7)) *tms-latch*)
            (progn
              (setq *tms-addr* (logior (ash (logand v #x3F) 8) *tms-latch*))
              (when (= (logand v #x40) 0)
                (setq *tms-read-buf* (aref *tms-vram* *tms-addr*)
                      *tms-addr* (logand (+ *tms-addr* 1) #x3FFF)))))))
  nil)

(defun tms-irq-p ()
  "1 when both VBlank frame flag (status bit 7) and IE (R1 bit 5) are set, else 0"
  (if (and (/= (logand *tms-status* #x80) 0)
           (/= (logand (aref *tms-regs* 1) #x20) 0))
      1 0))

(defun tms-vblank ()
  "latch VBlank frame flag (status bit 7)"
  (setq *tms-status* (logior *tms-status* #x80))
  nil)

;;; ---- a line -------------------------------------------------------------------------------------------

;; TMS-LINE, the line that begins, and TMS-PIXEL, a pixel of the picture as #x00RRGGBB
(define-layer-rows tms isa.tms9918a:picture
  ;; every line counts as one that sees all 64 pages: room for a page written before each line, and as many again
  (vram i (aref *tms-vram* i) :page 256 :marks *tms-marks* :copies 512)
  (r i (aref *tms-regs* i))
  (colours i (aref *tms-palette* i))
  ;; the first one, and none while the frame flag is set ([TMS9918A-DM] 2.3.3)
  (fifth n (when (= (logand *tms-status* #xC0) 0) (setq *tms-status* (logior (logand *tms-status* #xE0) #x40 n))))
  (collision n (setq *tms-status* (logior *tms-status* #x20))))
