;;;; sample.lisp - instructional USB host controller: root-hub port + DMA TD doorbell.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Demonstrates how to model a USB host controller under src/dev/usb/:
;;;;   - Derive from DEV (:include dev) for root-hub, ring/list, and IRQ registers.
;;;;   - Real controllers (ohci, ehci, xhci) derive from DEV.USB.CORE (src/dev/usb/core)
;;;;     for USB 2.0/3.0 SETUP constants and DMA helpers, with zero host USB APIs.

(in-package :dev.usb.sample)

(defconstant +reg-cmd+ #x00)       ; bit 0: run, bit 1: doorbell
(defconstant +reg-status+ #x04)    ; bit 0: xfer-done (W1C)
(defconstant +reg-portsc+ #x08)    ; bit 0: device-connected, bit 1: port-enabled
(defconstant +reg-td-pa+ #x0C)     ; physical address of transfer descriptor

(defstruct (sample-usb (:include dev) (:conc-name susb-))
  (xfers 0 :type u64))

(defun sample-usb-reset (u)
  (declare (type sample-usb u))
  (dev-reset u)
  (setf (susb-xfers u) 0)
  nil)

(defun sample-usb-read (u off)
  (declare (type sample-usb u) (type u32 off))
  (dev-read u off))

(defun sample-usb-write (u off v mask)
  (declare (type sample-usb u) (type u32 off v mask))
  (case (logand off #xFFC)
    (#.+reg-cmd+
     (dev-store u +reg-cmd+ v mask)
     (when (and (logbitp 0 (dev-reg u +reg-cmd+))
                (= (logand v mask 2) 2))
       (let ((td-hdr (dev-dma-read32 (dev-reg u +reg-td-pa+))))
         (declare (ignore td-hdr))
         (setf (susb-xfers u) (+ (susb-xfers u) 1))
         (dev-set-bits u +reg-status+ 1)
         (setf (dev-irq u) 1))))
    (#.+reg-status+
     (dev-w1c u +reg-status+ v mask)
     (when (= (logand (dev-reg u +reg-status+) 1) 0)
       (setf (dev-irq u) 0)))
    (otherwise
     (dev-store u off v mask)))
  nil)
