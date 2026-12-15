;;;; sample.lisp - instructional I/O device: declarative GPIO direction/data/IRQ registers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Demonstrates how to model GPIO, UART, or parallel I/O blocks under src/dev/io/:
;;;;   - Derive from DEV (:include dev) for register storage, byte-lane merging, and IRQ lines.
;;;;   - Separate external pin inputs from output latches and compute effective pin state cleanly.

(in-package :dev.io.sample)

(defconstant +reg-dir+ #x00)       ; 1 = output, 0 = input (32 pins)
(defconstant +reg-out+ #x04)       ; output latch
(defconstant +reg-in+ #x08)        ; sampled pin levels (RO)
(defconstant +reg-irq-en+ #x0C)    ; rising-edge IRQ enable per pin
(defconstant +reg-irq-sts+ #x10)   ; pending IRQ per pin (W1C)

(defstruct (sample-io (:include dev) (:conc-name sio-))
  (ext-in 0 :type u32))

(defun sample-io-reset (d)
  (declare (type sample-io d))
  (dev-reset d)
  (setf (sio-ext-in d) 0)
  nil)

(defun refresh-irq (d)
  (declare (type sample-io d))
  (setf (dev-irq d) (if (/= (logand (dev-reg d +reg-irq-sts+) (dev-reg d +reg-irq-en+)) 0) 1 0))
  nil)

(defun sample-io-set-pins (d pins)
  "Drive external input pin levels and latch rising-edge interrupts."
  (declare (type sample-io d) (type u32 pins))
  (let* ((old (sio-ext-in d))
         (dir (dev-reg d +reg-dir+))
         (rising (logand pins (lognot old) (lognot dir))))
    (declare (type u32 old dir rising))
    (setf (sio-ext-in d) pins)
    (when (/= rising 0)
      (dev-set-bits d +reg-irq-sts+ rising)
      (refresh-irq d)))
  nil)

(defun sample-io-read (d off)
  (declare (type sample-io d) (type u32 off))
  (case (logand off #xFFC)
    (#.+reg-in+
     (let ((dir (dev-reg d +reg-dir+)))
       (logior (logand (dev-reg d +reg-out+) dir)
               (logand (sio-ext-in d) (lognot dir)))))
    (otherwise (dev-read d off))))

(defun sample-io-write (d off v mask)
  (declare (type sample-io d) (type u32 off v mask))
  (case (logand off #xFFC)
    (#.+reg-in+ nil)
    (#.+reg-irq-sts+
     (dev-w1c d +reg-irq-sts+ v mask)
     (refresh-irq d))
    (#.+reg-irq-en+
     (dev-store d +reg-irq-en+ v mask)
     (refresh-irq d))
    (otherwise
     (dev-store d off v mask)))
  nil)
