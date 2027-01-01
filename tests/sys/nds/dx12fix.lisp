;;;; dx12fix.lisp - minimal board fixture for nds_dx12_present (pic.lisp + gpushow.lisp over DX12).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nds)

(defconstant +vram-store+ #x10100000)
(defconstant +changed-pal+ 41)
(defconstant +changed-map+ 43)
(defconstant +changed-all+ (- (ash 1 44) 1))

(declaim (type u64 *pic-changed* *opt-bands*)
         (type (simple-array u8 (2048)) *tpal*))
(defparameter *pic-changed* +changed-all+)
(defparameter *opt-bands* 0)
(defvar *tpal* (make-array 2048 :element-type 'u8 :initial-element 0))

(defun nds-vram-read (width space offset)
  (declare (type u8 width space) (type u32 offset) (ignore width space offset))
  0)

(defun nds-pal-read (width offset)
  (declare (type u8 width) (type u32 offset) (ignore width))
  (logior (aref *tpal* (logand offset #x7FF))
          (ash (aref *tpal* (logand (+ offset 1) #x7FF)) 8)))

(defun nds-oam-read (width offset)
  (declare (type u8 width) (type u32 offset) (ignore width offset))
  #x0200)

(defun board-irq-raise (bit)
  (declare (type u8 bit) (ignore bit))
  nil)
