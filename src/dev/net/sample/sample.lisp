;;;; sample.lisp - instructional network device: MMIO MAC/ring + abstract lib:net state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Demonstrates how to model a NIC, Wi-Fi, or Bluetooth controller under src/dev/net/:
;;;;   - Derive from DEV (:include dev) for MAC/ring/IRQ MMIO registers.
;;;;   - Route host/loopback packet I/O through src/lib/net.lisp (NET-OPEN, NET-CLOSE)
;;;;     rather than calling host socket APIs directly.

(in-package :dev.net.sample)

(defconstant +reg-ctrl+ #x00)       ; bit 0: link up / open socket
(defconstant +reg-status+ #x04)     ; bit 0: link active, bit 1: tx-done (W1C)
(defconstant +reg-tx-pa+ #x08)      ; physical address of TX frame header
(defconstant +reg-tx-len+ #x0C)     ; frame byte length (writes trigger TX)

(defstruct (sample-net (:include dev) (:conc-name snet-))
  (sock +net-fail+ :type u32)
  (tx-frames 0 :type u64))

(defun sample-net-reset (n)
  (declare (type sample-net n))
  (dev-reset n)
  (when (/= (snet-sock n) +net-fail+)
    (net-close (snet-sock n))
    (setf (snet-sock n) +net-fail+))
  (setf (snet-tx-frames n) 0)
  nil)

(defun sample-net-read (n off)
  (declare (type sample-net n) (type u32 off))
  (dev-read n off))

(defun sample-net-write (n off v mask)
  (declare (type sample-net n) (type u32 off v mask))
  (case (logand off #xFFC)
    (#.+reg-ctrl+
     (dev-store n +reg-ctrl+ v mask)
     (if (= (logand (dev-reg n +reg-ctrl+) 1) 1)
         (progn
           (when (= (snet-sock n) +net-fail+)
             (setf (snet-sock n) (net-open +net-inet+ +net-dgram+ 0)))
           (dev-set-bits n +reg-status+ 1))
         (dev-clear-bits n +reg-status+ 1)))
    (#.+reg-status+
     (dev-w1c n +reg-status+ (logand v 2) mask)
     (when (= (logand (dev-reg n +reg-status+) 2) 0)
       (setf (dev-irq n) 0)))
    (#.+reg-tx-len+
     (dev-store n +reg-tx-len+ v mask)
     (when (> (dev-reg n +reg-tx-len+) 0)
       (let ((first-byte (dev-dma-read8 (dev-reg n +reg-tx-pa+))))
         (declare (ignore first-byte))
         (setf (snet-tx-frames n) (+ (snet-tx-frames n) 1))
         (dev-set-bits n +reg-status+ 2)
         (setf (dev-irq n) 1))))
    (otherwise
     (dev-store n off v mask)))
  nil)
