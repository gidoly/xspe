;;;; sample.lisp - instructional SoC collection: composing sub-blocks over MMIO windows.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Demonstrates how to model a multi-block SoC collection under src/dev/soc/:
;;;;   - Compose reusable dev/<cat>/<chip> sub-blocks inside one SoC struct.
;;;;   - Dispatch MMIO window offsets statically with zero host-backend specifics.

(in-package :dev.soc.sample)

(defconstant +win-sys+ #x0000)     ; 0x0000..0x0FFF: SoC ID/clock/reset block
(defconstant +win-dma+ #x1000)     ; 0x1000..0x1FFF: SoC DMA engine block
(defconstant +soc-id+ #x534F4330)   ; "SOC0"

(defstruct (sample-soc (:include dev) (:conc-name ssoc-))
  (sys (make-dev) :type dev)
  (dma (make-dev) :type dev))

(defun sample-soc-reset (s)
  (declare (type sample-soc s))
  (dev-reset s)
  (dev-reset (ssoc-sys s))
  (dev-reset (ssoc-dma s))
  (setf (dev-reg (ssoc-sys s) 0) +soc-id+)
  nil)

(defun sample-soc-read (s off)
  (declare (type sample-soc s) (type u32 off))
  (let ((win (logand off #xF000))
        (sub (logand off #x0FFF)))
    (cond ((= win +win-sys+) (dev-read (ssoc-sys s) sub))
          ((= win +win-dma+) (dev-read (ssoc-dma s) sub))
          (t (dev-read s off)))))

(defun sample-soc-write (s off v mask)
  (declare (type sample-soc s) (type u32 off v mask))
  (let ((win (logand off #xF000))
        (sub (logand off #x0FFF)))
    (cond ((= win +win-sys+) (dev-write (ssoc-sys s) sub v mask))
          ((= win +win-dma+) (dev-write (ssoc-dma s) sub v mask))
          (t (dev-write s off v mask))))
  (setf (dev-irq s) (if (or (/= (dev-irq (ssoc-sys s)) 0)
                            (/= (dev-irq (ssoc-dma s)) 0))
                        1 0))
  nil)
