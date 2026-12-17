;;;; grvdxil.lisp - grvspvk.lisp's graphs compiled through the shared grv -> DXIL back end (src/isel/grvdxil.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(defconstant +gdt-words+ 32768)

(declaim (type (simple-array u32 (32768)) *gst-mem* *gst-in*)
         (type (simple-array u32 (8192)) *gst-frame*)
         (type (simple-array u32 (4096)) *gst-banks*)
         (type (simple-array u32 (16)) *gst-params*)
         (type u32 *gst-rng*))
(defvar *gst-mem* (make-array 32768 :element-type 'u32 :initial-element 0))
(defvar *gst-in* (make-array 32768 :element-type 'u32 :initial-element 0))
(defvar *gst-frame* (make-array 8192 :element-type 'u32 :initial-element 0))
(defvar *gst-banks* (make-array 4096 :element-type 'u32 :initial-element 0))
(defvar *gst-params* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *gst-rng* #x2545F491)
(defvar *grvdxil-out-dir* nil)

(defun grvrun-load (binding addr)
  (declare (type u32 binding addr) (ignorable binding))
  (aref *gst-mem* (logand (ash addr -2) (- +gdt-words+ 1))))

(defun grvrun-store (binding addr val)
  (declare (type u32 binding addr val) (ignorable binding))
  (setf (aref *gst-mem* (logand (ash addr -2) (- +gdt-words+ 1))) val)
  nil)

(defun grvrun-atomic (op binding addr val)
  (declare (type u32 op binding addr val) (ignorable binding))
  (let* ((i (logand (ash addr -2) (- +gdt-words+ 1))) (old (aref *gst-mem* i)))
    (declare (type u32 i old))
    (setf (aref *gst-mem* i) (cond ((= op 0) (wrap 32 (+ old val))) ((= op 1) (logand old val)) (t (logior old val))))
    old))

(defun gdt-rand ()
  (let ((x *gst-rng*))
    (declare (type u32 x))
    (setq x (logxor x (wrap 32 (ash x 13))))
    (setq x (logxor x (ash x -17)))
    (setq x (logxor x (wrap 32 (ash x 5))))
    (setq *gst-rng* x)))

(defparameter *gdt-specials*
  (make-array 24 :element-type 'u32
                 :initial-contents '(#x00000000 #x80000000 #x3F800000 #xBF800000 #x3FC00000 #x40400000 #x501502F9
                                     #xC0200000 #x7F800000 #xFF800000 #x7FC00000 #x7FC12345 #x7F800001 #xFFC00000
                                     #x00800000 #x00000001 #x007FFFFF #x80400000 #x7F7FFFFF #x3DCCCCCD #x0DA24260
                                     #x3F000000 #x4B000001 #xCF000000)))

(defun gdt-float-word ()
  (let ((r (gdt-rand)))
    (declare (type u32 r))
    (if (= (logand r 1) 0) (aref *gdt-specials* (mod (ash r -1) 24)) (gdt-rand))))

(defun gdt-fill (floats)
  (setq *gst-rng* #x2545F491)
  (dotimes (i +gdt-words+) (setf (aref *gst-mem* i) 0))
  (dotimes (w 128)
    (dotimes (i 8)
      (setf (aref *gst-mem* (+ (* w 256) i)) (if (= floats 1) (gdt-float-word) (gdt-rand)))))
  (dotimes (k 16) (setf (aref *gst-params* k) (+ (* k #x01010101) 7)))
  (dotimes (i +gdt-words+) (setf (aref *gst-in* i) (aref *gst-mem* i)))
  nil)

(defvar *gdt-want* (make-array 32768 :element-type 'u32 :initial-element 0))

(defun gdt-run ()
  (grvrun-prepare)
  (dotimes (k 16) (setf (aref *gst-frame* (+ +gf-param+ k)) (aref *gst-params* k)))
  (let ((why 0))
    (dotimes (gx 2)
      (dotimes (wave 8)
        (setf (aref *gst-frame* +gf-ctl+) 255)
        (let ((r (grvrun-wave *gst-frame* *gst-banks* gx 0 0 (* wave 8))))
          (when (/= r 0) (setq why r)))))
    why))

(defun gdt-check-expansions (k floats)
  (gst-graph k)
  (let ((why (gdt-run)) (apart 0))
    (dotimes (i +gdt-words+) (setf (aref *gdt-want* i) (aref *gst-mem* i)))
    (when (and (= why 0) (= floats 1))
      (dotimes (i +gdt-words+) (setf (aref *gst-mem* i) (aref *gst-in* i)))
      (gst-graph k)
      (grv-expand-graph *grvdxil-expanded* +grvdxil-expand-slot+)
      (setq why (gdt-run))
      (dotimes (i +gdt-words+) (when (/= (aref *gst-mem* i) (aref *gdt-want* i)) (setq apart (+ apart 1))))
      (dotimes (i +gdt-words+) (setf (aref *gst-mem* i) (aref *gdt-want* i))))
    (values why apart)))

(defun gdt-hash (n)
  (let ((buf (isa.dxil:dxm-out *gd-m*)) (h #x811C9DC5))
    (dotimes (i n h)
      (setq h (wrap 32 (* (logxor h (aref buf i)) #x01000193))))))

(defun gdt-magic-ok-p (n)
  (let ((buf (isa.dxil:dxm-out *gd-m*)))
    (and (>= n 32)
         (= (aref buf 0) 68)
         (= (aref buf 1) 88)
         (= (aref buf 2) 66)
         (= (aref buf 3) 67))))
