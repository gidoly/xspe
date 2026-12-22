;;;; gsplcd.lisp - gsp::Lcd, 3DS LCD backlight, brightness, luminance & LED service.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After 3dbrew ("GSP Services#gsp::Lcd"), libctru's gsplcd.h, and Azahar's
;;;; core/hle/service/gsp/gsp_lcd.cpp [AZAHAR] (unverified on a console):
;;;;
;;;;   * Tracks top & bottom LCD backlight power mask (bit 0 = top, bit 1 = bottom),
;;;;     per-screen brightness and luminance, LED force-off state, and LCD vendor ID.
;;;;   * Implements PowerOnAllBacklights (#x0A), PowerOffAllBacklights (#x0B),
;;;;     PowerOnBacklight (#x0C), PowerOffBacklight (#x0D), SetLedForceOff (#x0E),
;;;;     GetVendors (#x0F), SetBrightness (#x11), SetBrightnessRaw (#x12),
;;;;     GetBrightness (#x13), and GetLuminance (#x14).
;;;;
;;;; Each body reads the request before it writes the reply over it.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::gsp-lcd" :services ("gsp::Lcd") :commands ())

(declaim (type u32 *lcd-backlight* *lcd-led-force-off* *lcd-vendors*)
         (type (simple-array u32 (2)) *lcd-brightness* *lcd-luminance*))

(defparameter *lcd-backlight* 3)
(defparameter *lcd-led-force-off* 0)
(defparameter *lcd-vendors* 1)
(defparameter *lcd-brightness* (make-array 2 :element-type 'u32 :initial-element 3))
(defparameter *lcd-luminance* (make-array 2 :element-type 'u32 :initial-element 60))

(defun gsplcd-reset ()
  (setq *lcd-backlight* 3 *lcd-led-force-off* 0 *lcd-vendors* 1)
  (setf (aref *lcd-brightness* 0) 3 (aref *lcd-brightness* 1) 3
        (aref *lcd-luminance* 0) 60 (aref *lcd-luminance* 1) 60)
  nil)

(defun gsplcd-reply (normal translate)
  (declare (type u32 normal translate))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 +ok+)
  (dotimes (k (- normal 1)) (out (+ k 2) 0))
  nil)

(defun gsplcd-set-brightness (mask level raw)
  (declare (type u32 mask level raw))
  (let ((lum (if (= raw 1) level (* level 20))))
    (declare (type u32 lum))
    (when (/= (logand mask 1) 0)
      (setf (aref *lcd-brightness* 0) level (aref *lcd-luminance* 0) lum))
    (when (/= (logand mask 2) 0)
      (setf (aref *lcd-brightness* 1) level (aref *lcd-luminance* 1) lum)))
  nil)

(defun gsplcd-run ()
  (case *ipc-cmd*
    (#x0A (setq *lcd-backlight* 3) (gsplcd-reply 1 0))        ; PowerOnAllBacklights
    (#x0B (setq *lcd-backlight* 0) (gsplcd-reply 1 0))        ; PowerOffAllBacklights
    (#x0C (setq *lcd-backlight* (logior *lcd-backlight* (logand (in 1) 3)))
          (gsplcd-reply 1 0))                                 ; PowerOnBacklight
    (#x0D (setq *lcd-backlight* (logand *lcd-backlight* (lognot (logand (in 1) 3))))
          (gsplcd-reply 1 0))                                 ; PowerOffBacklight
    (#x0E (setq *lcd-led-force-off* (logand (in 1) 1))        ; SetLedForceOff
          (gsplcd-reply 1 0))
    (#x0F (gsplcd-reply 2 0) (out 2 *lcd-vendors*))           ; GetVendors
    (#x11 (gsplcd-set-brightness (in 1) (in 2) 0)             ; SetBrightness
          (gsplcd-reply 1 0))
    (#x12 (gsplcd-set-brightness (in 1) (in 2) 1)             ; SetBrightnessRaw
          (gsplcd-reply 1 0))
    (#x13 (let ((scr (in 1)))                                 ; GetBrightness
            (declare (type u32 scr))
            (if (< scr 2)
                (progn (gsplcd-reply 2 0) (out 2 (aref *lcd-brightness* scr)))
                (ipc-error +r-out-of-range+))))
    (#x14 (let ((scr (in 1)))                                 ; GetLuminance
            (declare (type u32 scr))
            (if (< scr 2)
                (progn (gsplcd-reply 2 0) (out 2 (aref *lcd-luminance* scr)))
                (ipc-error +r-out-of-range+))))
    (t (ipc-unknown (iface-of "xspe::ctr::gsp-lcd") *ipc-cmd*)))
  nil)

(defun ipc-gsplcd () (gsplcd-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x0A #x0B #x0C #x0D #x0E #x0F #x11 #x12 #x13 #x14))
    (ctr-body-add "xspe::ctr::gsp-lcd" c 'ipc-gsplcd)))
