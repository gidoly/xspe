;;;; mcu.lisp - mcu::HWC, 3DS MCU Hardware Control service.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After 3dbrew ("MCU Services#mcu::HWC"), libctru's mcuhwc.h, and Azahar's
;;;; core/hle/service/mcu/hwc.cpp [AZAHAR] (unverified on a console):
;;;;
;;;;   * Maintains a 256-byte MCU register file with realistic hardware defaults
;;;;     (FW 3.0, 100% battery, 4.1V, volume 63, 3D slider 0, adapter connected).
;;;;   * Implements ReadRegister (#x01), WriteRegister (#x02), GetBatteryVoltage (#x04),
;;;;     GetBatteryLevel (#x05), SetPowerLedState (#x06), SetWifiLedState (#x07),
;;;;     SetCameraLedState (#x08), Set3DLEDState (#x09), SetInfoLEDPattern (#x0A),
;;;;     GetSoundVolume (#x0B), SetSoundVolume (#x0C), GetFwVerHigh (#x0F),
;;;;     GetFwVerLow (#x10), and Get3DSliderLevel (#x11).
;;;;
;;;; Each body reads the request before it writes the reply over it.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::mcu-hwc" :services ("mcu::HWC") :commands ())

(declaim (type (simple-array u8 (256)) *mcu-regs*)
         (type u32 *mcu-power-led* *mcu-wifi-led* *mcu-cam-led* *mcu-3d-led*
               *mcu-volume* *mcu-3d-slider* *mcu-info-led-hdr* *mcu-info-led-rgb*))

(defparameter *mcu-regs* (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *mcu-power-led* 1)
(defparameter *mcu-wifi-led* 0)
(defparameter *mcu-cam-led* 0)
(defparameter *mcu-3d-led* 0)
(defparameter *mcu-volume* 63)
(defparameter *mcu-3d-slider* 0)
(defparameter *mcu-info-led-hdr* 0)
(defparameter *mcu-info-led-rgb* 0)

(defun mcu-reset ()
  (dotimes (i 256) (setf (aref *mcu-regs* i) 0))
  (setf (aref *mcu-regs* #x00) 3        ; FW major
        (aref *mcu-regs* #x01) 0        ; FW minor
        (aref *mcu-regs* #x08) 0        ; 3D slider
        (aref *mcu-regs* #x09) 63       ; volume slider
        (aref *mcu-regs* #x0A) #x29     ; battery voltage (4.1V)
        (aref *mcu-regs* #x0B) 100      ; battery level (100%)
        (aref *mcu-regs* #x0F) 1)       ; power status: adapter plugged
  (setq *mcu-power-led* 1
        *mcu-wifi-led* 0
        *mcu-cam-led* 0
        *mcu-3d-led* 0
        *mcu-volume* 63
        *mcu-3d-slider* 0
        *mcu-info-led-hdr* 0
        *mcu-info-led-rgb* 0)
  nil)

(defun mcu-reply (normal translate)
  (declare (type u32 normal translate))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 +ok+)
  (dotimes (k (- normal 1)) (out (+ k 2) 0))
  nil)

(defun mcu-cmd-read-reg ()
  ;; ReadRegister (#x01): (in 1)=reg, (in 2)=size, (in 3)=desc, (in 4)=out_ea
  (let ((reg (logand (in 1) #xFF))
        (sz (min (in 2) 256))
        (ea (in 4)))
    (declare (type u32 reg sz ea))
    (unless (or (= ea 0) (= sz 0))
      (dotimes (i sz)
        (wr8 (+ ea i) (aref *mcu-regs* (logand (+ reg i) #xFF)))))
    (mcu-reply 1 0))
  nil)

(defun mcu-cmd-write-reg ()
  ;; WriteRegister (#x02): (in 1)=reg, (in 2)=size, (in 3)=desc, (in 4)=in_ea
  (let ((reg (logand (in 1) #xFF))
        (sz (min (in 2) 256))
        (ea (in 4)))
    (declare (type u32 reg sz ea))
    (unless (or (= ea 0) (= sz 0))
      (dotimes (i sz)
        (setf (aref *mcu-regs* (logand (+ reg i) #xFF)) (rd8 (+ ea i)))))
    (mcu-reply 1 0))
  nil)

(defun mcu-run ()
  (case *ipc-cmd*
    (#x01 (mcu-cmd-read-reg))                                 ; ReadRegister
    (#x02 (mcu-cmd-write-reg))                                ; WriteRegister
    (#x04 (mcu-reply 2 0) (out 2 (aref *mcu-regs* #x0A)))     ; GetBatteryVoltage
    (#x05 (mcu-reply 2 0) (out 2 (aref *mcu-regs* #x0B)))     ; GetBatteryLevel
    (#x06 (setq *mcu-power-led* (in 1)) (mcu-reply 1 0))      ; SetPowerLedState
    (#x07 (setq *mcu-wifi-led* (in 1)) (mcu-reply 1 0))       ; SetWifiLedState
    (#x08 (setq *mcu-cam-led* (in 1)) (mcu-reply 1 0))        ; SetCameraLedState
    (#x09 (setq *mcu-3d-led* (in 1)) (mcu-reply 1 0))         ; Set3DLEDState
    (#x0A (setq *mcu-info-led-hdr* (in 1)                     ; SetInfoLEDPattern
                *mcu-info-led-rgb* (in 2))
          (mcu-reply 1 0))
    (#x0B (mcu-reply 2 0) (out 2 *mcu-volume*))               ; GetSoundVolume
    (#x0C (let ((v (min (in 1) 63)))                          ; SetSoundVolume
            (declare (type u32 v))
            (setq *mcu-volume* v)
            (setf (aref *mcu-regs* #x09) (logand v #xFF))
            (mcu-reply 1 0)))
    (#x0F (mcu-reply 2 0) (out 2 (aref *mcu-regs* #x00)))     ; GetFwVerHigh
    (#x10 (mcu-reply 2 0) (out 2 (aref *mcu-regs* #x01)))     ; GetFwVerLow
    (#x11 (mcu-reply 2 0) (out 2 *mcu-3d-slider*))            ; Get3DSliderLevel
    (t (ipc-unknown (iface-of "xspe::ctr::mcu-hwc") *ipc-cmd*)))
  nil)

(defun ipc-mcu () (mcu-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x02 #x04 #x05 #x06 #x07 #x08 #x09 #x0A #x0B #x0C #x0F #x10 #x11))
    (ctr-body-add "xspe::ctr::mcu-hwc" c 'ipc-mcu)))
