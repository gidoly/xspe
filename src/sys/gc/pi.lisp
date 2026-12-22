;;;; pi.lisp - the processor interface: the interrupt cause and mask, the CPU's FIFO registers, the console's revision.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [DOLPHIN] Source/Core/Core/HW/ProcessorInterface.cpp and .h. The
;;;; registers at 0C003000h, 32 bits each:
;;;;
;;;;   00 INTSR   the interrupt causes: 0 GP error, 1 the reset switch, 2 DI,
;;;;              3 SI, 4 EXI, 5 AI, 6 DSP, 7 MI, 8 VI, 9 PE token, 10 PE
;;;;              finish, 11 CP, 12 debug, 13 HSP; bit 16 the reset switch's
;;;;              state (1: not pressed, never masked). A write clears the
;;;;              causes it has set (a device's own stay as the device holds
;;;;              them: PI-SET).
;;;;   04 INTMR   the mask
;;;;   0C, 10, 14 the CPU's FIFO base, end and write pointer (32-byte
;;;;              aligned): the graphics FIFO's, which GX takes at once (gx.lisp)
;;;;   18 FIFO reset, 1C and 20 the error cause and address, 24 the reset
;;;;              code, 28 an unknown register (#x1FF), 2C the Flipper's
;;;;              revision (#x246500B1, rev C), 30 the bus strength
;;;;
;;;; The external interrupt reaches the CPU while INTSR & INTMR is not 0
;;;; (loop.lisp, PI-PENDING-P). After the IPL the causes are the reset
;;;; switch's state and VI's ([DOLPHIN] Init).

(in-package :sys.gc)

(defconstant +int-di+ #x4)
(defconstant +int-si+ #x8)
(defconstant +int-exi+ #x10)
(defconstant +int-ai+ #x20)
(defconstant +int-dsp+ #x40)
(defconstant +int-mi+ #x80)
(defconstant +int-vi+ #x100)
(defconstant +int-pe-token+ #x200)
(defconstant +int-pe-finish+ #x400)
(defconstant +int-cp+ #x800)
(defconstant +int-acr+ #x4000)          ; Hollywood ACR/IPC interrupt line (src/sys/wii)
(defconstant +rsw-up+ #x10000)        ; the reset switch's state: not pressed

(declaim (type u32 *pi-cause* *pi-mask* *pi-fifo-base* *pi-fifo-end* *pi-fifo-wptr* *pi-reset-code*
               *pi-error-cause* *pi-unknown* *pi-bus-strength*))
(defparameter *pi-cause* 0)
(defparameter *pi-mask* 0)
(defparameter *pi-fifo-base* 0)
(defparameter *pi-fifo-end* 0)
(defparameter *pi-fifo-wptr* 0)
(defparameter *pi-reset-code* 0)
(defparameter *pi-error-cause* 0)
(defparameter *pi-unknown* #x1FF)
(defparameter *pi-bus-strength* #x02492492)

(defun pi-reset ()
  (setq *pi-cause* (logior +rsw-up+ +int-vi+) *pi-mask* 0 *pi-fifo-base* 0 *pi-fifo-end* 0 *pi-fifo-wptr* 0
        *pi-reset-code* 0 *pi-error-cause* 0 *pi-unknown* #x1FF *pi-bus-strength* #x02492492)
  (gx-wgp-reset)
  nil)

(defun pi-set (bits on)
  "a device's interrupt line(s) BITS raised (ON 1) or lowered"
  (declare (type u32 bits) (type u8 on))
  (setq *pi-cause* (if (= on 1) (logior *pi-cause* bits) (logandc2 *pi-cause* bits)))
  nil)

(defmacro pi-pending-p () `(/= (logand *pi-cause* *pi-mask* #xFFFF) 0))

(defun pi-read32 (off)
  (declare (type u32 off))
  (case off
    (#x00 *pi-cause*)
    (#x04 *pi-mask*)
    (#x0C *pi-fifo-base*)
    (#x10 *pi-fifo-end*)
    (#x14 *pi-fifo-wptr*)
    (#x1C *pi-error-cause*)
    (#x20 0)
    (#x24 *pi-reset-code*)
    (#x28 *pi-unknown*)
    (#x2C #x246500B1)
    (#x30 *pi-bus-strength*)
    (t (io-unknown +dev-pi+ off 32 0 0) 0)))

(defun pi-write32 (off v)
  (declare (type u32 off v))
  (case off
    (#x00 (setq *pi-cause* (logior (logandc2 *pi-cause* v) +rsw-up+))
          (when (/= (logand v +int-di+) 0) (di-update-irq))
          (when (/= (logand v +int-si+) 0) (si-update-interrupts))
          (when (/= (logand v +int-exi+) 0) (exi-update-interrupts))
          (when (/= (logand v +int-ai+) 0) (ai-update-interrupts))
          (when (/= (logand v +int-dsp+) 0) (dsp-update-interrupts))
          (when (/= (logand v +int-mi+) 0) (mi-update-irq))
          (when (/= (logand v +int-vi+) 0) (vi-update-interrupts))
          (when (/= (logand v (logior +int-pe-token+ +int-pe-finish+)) 0) (pe-lines))
          (when (/= (logand v +int-cp+) 0) (cp-lines))
          (when (/= (logand v +int-acr+) 0) (hw-update-irqs)))
    (#x04 (setq *pi-mask* v))
    (#x0C (setq *pi-fifo-base* (logand v (if (= +gc-wii+ 1) #x1FFFFFE0 #x03FFFFE0))))
    (#x10 (setq *pi-fifo-end* (logand v (if (= +gc-wii+ 1) #x1FFFFFE0 #x03FFFFE0))))
    (#x14 (setq *pi-fifo-wptr* (logand v (if (= +gc-wii+ 1) #x1FFFFFE0 #x03FFFFE0)))
          (gx-wgp-reset))
    (#x18 (when (= (logand v 1) 1) (gx-fifo-reset)))
    (#x1C (setq *pi-error-cause* (logand v 7)))
    (#x24 (setq *pi-reset-code* v))
    (#x28 (setq *pi-unknown* v))
    (#x2C nil)
    (#x30 (setq *pi-bus-strength* v))
    (t (io-unknown +dev-pi+ off 32 1 v)))
  nil)
