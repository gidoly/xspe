;;;; display.lisp - the PS5's display: how a scan-out buffer is laid out and shown.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The scan-out buffers, the flip queue, vblanks and labels are the Orbis
;;;; display's (src/os/orbis/display.lisp); this file is the PS5's
;;;; DISPLAY-SHOW, which that file calls at a flip. It does not depend on
;;;; the HLE.
;;;;
;;;; Every PS5 scan-out buffer has the GPU's render-target tile mode
;;;; (isa.rdna's rt-tile-offset): VideoOut takes only tiling mode 0, and
;;;; lays the buffer out as kRenderTarget (KytyPS5's
;;;; src/graphics/presentation/videoOut.cpp, BufferAttributeGroup::ImageInfo
;;;; [KYTYPS5]). A buffer the GPU drew is shown from its image on the device
;;;; (src/isel/rdnavk.lisp); another one's pixels are read from guest
;;;; memory, detiled, and shown as a picture (src/present/picture.lisp).
;;;;
;;;; The pixel formats (64-bit codes) and their layouts as KytyPS5's
;;;; src/graphics/host_gpu/renderer/image/imageInfo.h lists them
;;;; (VIDEO_OUT_FORMAT_POLICIES [KYTYPS5]): 8-8-8-8 sRGB in R G B A order
;;;; (#x8000000022000000) or B G R A (#x8000000000000000); 10-10-10-2 with R
;;;; in the low bits (#x8100000022000000, #x8100000622000000) or B
;;;; (#x8100000000000000, #x8100000600000000); 16-16-16-16 float with R
;;;; first (#xC001000622000000) or B (#xC001000600000000). A buffer of another
;;;; format is refused, once, with its code.

(in-package :sys.ps5)

(defconstant +pf-rgba8-srgb+ #x8000000022000000)
(defconstant +pf-bgra8-srgb+ #x8000000000000000)
(defconstant +pf-rgb10a2+ #x8100000022000000)
(defconstant +pf-bgr10a2+ #x8100000000000000)
(defconstant +pf-rgb10a2-linear+ #x8100000622000000)
(defconstant +pf-bgr10a2-linear+ #x8100000600000000)
(defconstant +pf-rgba16f+ #xC001000622000000)
(defconstant +pf-bgra16f+ #xC001000600000000)

(declaim (type u64 *dsp-refused*))
(defparameter *dsp-refused* 0)          ; the last format refused, so that it is said once

(defun display-bytes (format)
  "the bytes a pixel of FORMAT, 0 for a format not known"
  (declare (type u64 format))
  (cond ((or (= format +pf-rgba8-srgb+) (= format +pf-bgra8-srgb+) (= format +pf-rgb10a2+)
             (= format +pf-bgr10a2+) (= format +pf-rgb10a2-linear+) (= format +pf-bgr10a2-linear+))
         4)
        ((or (= format +pf-rgba16f+) (= format +pf-bgra16f+)) 8)
        (t 0)))

(defun half-unorm8 (h)
  "an IEEE half in [0, 1] as a byte"
  (declare (type u32 h))
  (let ((f (bits16-f32 h)))
    (cond ((not (> f 0.0)) 0) ((>= f 1.0) 255) (t (floor (+ (* f 255.0) 0.5))))))

(defun swap-rb (w)
  "R G B A bytes (R lowest) from B G R A ones"
  (declare (type u32 w))
  (logior (ldb (byte 8 16) w) (logand w #xFF00FF00) (ash (ldb (byte 8 0) w) 16)))

(defun display-rgba (format at)
  "the pixel of FORMAT at guest address AT as R G B A bytes, R lowest"
  (declare (type u64 format) (type u32 at))
  (cond ((= format +pf-rgba8-srgb+) (mem-read 32 at :le))
        ((= format +pf-bgra8-srgb+) (swap-rb (mem-read 32 at :le)))
        ((or (= format +pf-rgba16f+) (= format +pf-bgra16f+))
         (let* ((q (mem-read 64 at :le))
                (w (logior (half-unorm8 (ldb (byte 16 0) q)) (ash (half-unorm8 (ldb (byte 16 16) q)) 8)
                           (ash (half-unorm8 (ldb (byte 16 32) q)) 16) #xFF000000)))
           (declare (type u32 w))
           (if (= format +pf-rgba16f+) w (swap-rb w))))
        (t (let* ((p (mem-read 32 at :le))
                  ;; 10-10-10-2: the low field first, its top 8 bits
                  (w (logior (ldb (byte 8 2) p) (ash (ldb (byte 8 12) p) 8) (ash (ldb (byte 8 22) p) 16)
                             (ash (* 85 (ldb (byte 2 30) p)) 24))))
             (declare (type u32 w))
             (if (or (= format +pf-rgb10a2+) (= format +pf-rgb10a2-linear+)) w (swap-rb w))))))

(defun display-show (i)
  "show buffer I through the presenter -> 1, or 0 when nothing was shown"
  (declare (type u32 i))
  (when (>= i +display-buffers+) (present:present-show-black) (return-from display-show 0))
  (let* ((w (aref *dsp-width* i)) (h (aref *dsp-height* i)) (base (aref *dsp-address* i))
         (format (aref *dsp-format* i)) (bytes (display-bytes format)))
    (declare (type u32 w h base bytes) (type u64 format))
    (when (= bytes 0)
      (unless (= format *dsp-refused*)
        (setq *dsp-refused* format)
        (say 0 "display: buffer " (udec i) " of pixel format " (hex format 16) " not shown (a format not described)"))
      (return-from display-show 0))
    ;; a buffer the GPU drew: its image on the device (shared core:gfx presenter)
    (let ((image (present:present-color-target-image present:*present* base)))
      (unless (= image 0)
        (say 2 "display: buffer " (udec i) " from the GPU's image (draws " (udec (present:pr-draws present:*present*))
             ", skipped " (udec (present:pr-skipped present:*present*)) ")")
        (present:present-frame-end present:*present* image)
        (setq *dsp-shown* (+ *dsp-shown* 1))
        (return-from display-show 1)))
    (when (or (= base 0) (= (present:present-picture w h) 0))
      (return-from display-show 0))
    (dotimes (y h)
      (dotimes (x w)
        (present:present-picture-put
         (+ x (* y w))
         (display-rgba format (wrap 32 (+ base (isa.rdna:rt-tile-offset bytes x y w)))))))
    (present:present-show)
    (setq *dsp-shown* (+ *dsp-shown* 1))
    1))
