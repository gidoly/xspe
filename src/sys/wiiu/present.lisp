;;;; present.lisp - Wii U dual-screen (TV + GamePad DRC) framebuffer scan-out, hashing and presenter hook.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wiiu)

(defconstant +wiiu-pic-w+ 1280)
(defconstant +wiiu-pic-h+ 1200)
(defconstant +wiiu-tv-h+  720)
(defconstant +wiiu-drc-x+ 213)
(defconstant +wiiu-drc-w+ 854)
(defconstant +wiiu-drc-h+ 480)

(declaim (type u64 *hash-every*))
(defparameter *hash-every* 0)

(defun wiiu-size ()
  (+ *tv-fb-w* (ash *tv-fb-h* 16)))

(defun wiiu-dual-size ()
  "Combined native dual-screen picture size: 1280 x 1200 (TV 1280x720 above centred GamePad 854x480)."
  (+ +wiiu-pic-w+ (ash +wiiu-pic-h+ 16)))

(defun tv-pixel (x y)
  "Active TV framebuffer pixel at (X, Y) as #x00RRGGBB."
  (declare (type u32 x y))
  (if (or (= *tv-enabled* 0) (= *tv-fb-addr* 0))
      0
      (let* ((ba (ram-backing-addr *tv-fb-addr*))
             (idx (+ x (* y *tv-fb-stride*))))
        (declare (type u32 ba idx))
        (if (= ba #xFFFFFFFF)
            0
            (case *tv-fb-fmt*
              (0 (ash (mem-read 32 (wrap 32 (+ ba (* idx 4)))) -8))
              (1 (logand (mem-read 32 (wrap 32 (+ ba (* idx 4)))) #xFFFFFF))
              (2 (rgb565-to-rgb888 (mem-read 16 (wrap 32 (+ ba (* idx 2))))))
              (t 0))))))

(defun drc-pixel (x y)
  "Active GamePad DRC framebuffer pixel at (X, Y) as #x00RRGGBB."
  (declare (type u32 x y))
  (if (or (= *drc-enabled* 0) (= *drc-fb-addr* 0))
      0
      (let* ((ba (ram-backing-addr *drc-fb-addr*))
             (idx (+ x (* y *drc-fb-stride*))))
        (declare (type u32 ba idx))
        (if (= ba #xFFFFFFFF)
            0
            (ash (mem-read 32 (wrap 32 (+ ba (* idx 4)))) -8)))))

(defun wiiu-dual-pixel (x y)
  "Dual-screen pixel at (X, Y) in the 1280 x 1200 native picture (TV 0,0,1280,720; GamePad 213,720,854,480)."
  (declare (type u32 x y))
  (cond ((< y +wiiu-tv-h+)
         (if (or (= *tv-enabled* 0) (= *tv-fb-addr* 0) (= *tv-fb-w* 0) (= *tv-fb-h* 0))
             0
             (let ((sx (if (= *tv-fb-w* +wiiu-pic-w+) x (floor (* x *tv-fb-w*) +wiiu-pic-w+)))
                   (sy (if (= *tv-fb-h* +wiiu-tv-h+) y (floor (* y *tv-fb-h*) +wiiu-tv-h+))))
               (declare (type u32 sx sy))
               (tv-pixel sx sy))))
        ((and (>= x +wiiu-drc-x+) (< x (+ +wiiu-drc-x+ +wiiu-drc-w+)))
         (if (or (= *drc-enabled* 0) (= *drc-fb-addr* 0) (= *drc-fb-w* 0) (= *drc-fb-h* 0))
             0
             (let* ((dx (- x +wiiu-drc-x+))
                    (dy (- y +wiiu-tv-h+))
                    (sx (if (= *drc-fb-w* +wiiu-drc-w+) dx (floor (* dx *drc-fb-w*) +wiiu-drc-w+)))
                    (sy (if (= *drc-fb-h* +wiiu-drc-h+) dy (floor (* dy *drc-fb-h*) +wiiu-drc-h+))))
               (declare (type u32 dx dy sx sy))
               (drc-pixel sx sy))))
        (t 0)))

(define-picture-hash wiiu-frame-hash (wiiu-size) (x y) (tv-pixel x y))

(declaim (notinline wiiu-show wiiu-gpu-reset wiiu-gpu-show wiiu-gpu-summary))
(defun wiiu-gpu-reset ()
  "Reset GPU presenter state: no-op without a GPU presenter."
  nil)

(defun wiiu-gpu-show ()
  "Show GPU-rendered target when active -> 1, else 0 to fall back to CPU scan-out."
  0)

(defun wiiu-gpu-summary ()
  "Print GPU presenter statistics: no-op without a GPU presenter."
  nil)

(defun wiiu-show ()
  "Show the dual-screen TV and GamePad picture: no-op without a presenter."
  nil)

(defun wiiu-frame ()
  "Complete one frame: present dual screens and hash TV when requested."
  (picture-frame-end *frames* 1 wiiu-show *hash-every* wiiu-frame-hash (wiiu-size))
  nil)
