;;;; sample.lisp - instructional storage controller: LBA/DMA command registers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Demonstrates how to model a block storage controller under src/dev/storage/:
;;;;   - Derive from DEV (:include dev) for LBA, sector-count, DMA, and status MMIO.
;;;;   - Real disk/flash controllers compose with DEV.STORAGE.BLK (src/dev/storage/blk)
;;;;     for raw/sparse images and write overlays, with zero host-specific I/O code.

(in-package :dev.storage.sample)

(defconstant +reg-cmd+ #x00)       ; 1: read sector to DMA_PA, 2: write sector from DMA_PA
(defconstant +reg-status+ #x04)    ; bit 0: done (W1C)
(defconstant +reg-lba+ #x08)
(defconstant +reg-dma-pa+ #x0C)
(defconstant +rf-bad-cmd+ 0)

(defstruct (sample-storage (:include dev) (:conc-name sstor-))
  (sectors 256 :type u32)
  (buf (make-array 512 :element-type 'u8 :initial-element 0) :type (simple-array u8 (512)))
  (io-count 0 :type u64))

(defun sample-storage-reset (s)
  (declare (type sample-storage s))
  (dev-reset s)
  (setf (sstor-io-count s) 0)
  nil)

(defun sample-storage-read (s off)
  (declare (type sample-storage s) (type u32 off))
  (dev-read s off))

(defun sample-storage-write (s off v mask)
  (declare (type sample-storage s) (type u32 off v mask))
  (case (logand off #xFFC)
    (#.+reg-cmd+
     (dev-store s +reg-cmd+ v mask)
     (let ((cmd (logand v mask))
           (pa (dev-reg s +reg-dma-pa+)))
       (declare (type u32 cmd) (type u64 pa))
       (cond ((= cmd 1)
              (dotimes (i 512) (dev-dma-write8 (+ pa i) (aref (sstor-buf s) i)))
              (setf (sstor-io-count s) (+ (sstor-io-count s) 1))
              (dev-set-bits s +reg-status+ 1)
              (setf (dev-irq s) 1))
             ((= cmd 2)
              (dotimes (i 512) (setf (aref (sstor-buf s) i) (dev-dma-read8 (+ pa i))))
              (setf (sstor-io-count s) (+ (sstor-io-count s) 1))
              (dev-set-bits s +reg-status+ 1)
              (setf (dev-irq s) 1))
             ((/= cmd 0)
              (dev-refuse s +rf-bad-cmd+ "sample-storage: unknown cmd ~X" cmd)))))
    (#.+reg-status+
     (dev-w1c s +reg-status+ v mask)
     (when (= (logand (dev-reg s +reg-status+) 1) 0)
       (setf (dev-irq s) 0)))
    (otherwise
     (dev-store s off v mask)))
  nil)
