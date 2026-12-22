;;;; qtm.lisp - qtm:u and qtm:s, New 3DS Super-Stable 3D Head-Tracking service.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After 3dbrew ("QTM Services") and libctru's qtm.h (unverified on a console):
;;;;
;;;;   * Maintains the 0x2C-byte (11-word) QTMHeadtrackingInfo telemetry record
;;;;     (flags byte0=head_detected, 4 IEEE-754 float32 eye coordinates, and
;;;;     viewing distance) plus barrier calibration & position state.
;;;;   * Exposes GetHeadtrackingInfoRaw (#x01), GetHeadtrackingInfo (#x02),
;;;;     IsHeadtrackingInfoAvailable (#x03), GetCameraCoordinates (#x04),
;;;;     CalibrateBarrier (#x05), SetBarrierPosition (#x06), IsInitialized (#x07),
;;;;     and GetBarrierPosition (#x08).
;;;;   * QTM-SET-HEAD-POSE injects live head-tracking coordinates for tests and
;;;;     host frontends.
;;;;
;;;; Each body reads the request before it writes the reply over it.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::qtm" :services ("qtm:u" "qtm:s") :commands ())

(declaim (type u32 *qtm-initialized* *qtm-available* *qtm-calibrated* *qtm-barrier-pos*)
         (type (simple-array u32 (11)) *qtm-info*))

(defparameter *qtm-initialized* 1)
(defparameter *qtm-available* 0)
(defparameter *qtm-calibrated* 0)
(defparameter *qtm-barrier-pos* 0)
(defparameter *qtm-info* (make-array 11 :element-type 'u32 :initial-element 0))

(defun qtm-reset ()
  (setq *qtm-initialized* 1 *qtm-available* 0 *qtm-calibrated* 0 *qtm-barrier-pos* 0)
  (dotimes (i 11) (setf (aref *qtm-info* i) 0))
  ;; Default neutral distance: 350.0f (#x43AF0000)
  (setf (aref *qtm-info* 8) #x43AF0000)
  nil)

(defun qtm-set-head-pose (detected lx ly rx ry dist)
  "inject head-tracking pose: DETECTED (0/1), eye coords LX/LY/RX/RY and DIST as IEEE-754 u32"
  (declare (type u32 detected lx ly rx ry dist))
  (let ((d (logand detected 1)))
    (declare (type u32 d))
    (setq *qtm-available* d)
    (setf (aref *qtm-info* 0) (if (= d 1) #x00000101 0)
          (aref *qtm-info* 1) lx
          (aref *qtm-info* 2) ly
          (aref *qtm-info* 3) rx
          (aref *qtm-info* 4) ry
          (aref *qtm-info* 8) dist))
  nil)

(defun qtm-reply (normal translate)
  (declare (type u32 normal translate))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 +ok+)
  (dotimes (k (- normal 1)) (out (+ k 2) 0))
  nil)

(defun qtm-write-info ()
  (qtm-reply 12 0)
  (dotimes (i 11)
    (out (+ 2 i) (aref *qtm-info* i)))
  nil)

(defun qtm-run ()
  (case *ipc-cmd*
    (#x01 (qtm-write-info))                                   ; GetHeadtrackingInfoRaw
    (#x02 (qtm-write-info))                                   ; GetHeadtrackingInfo
    (#x03 (qtm-reply 2 0) (out 2 *qtm-available*))            ; IsHeadtrackingInfoAvailable
    (#x04 (qtm-reply 5 0)                                     ; GetCameraCoordinates
          (out 2 (aref *qtm-info* 1))
          (out 3 (aref *qtm-info* 2))
          (out 4 (aref *qtm-info* 3))
          (out 5 (aref *qtm-info* 4)))
    (#x05 (setq *qtm-calibrated* 1) (qtm-reply 1 0))          ; CalibrateBarrier
    (#x06 (setq *qtm-barrier-pos* (in 1)) (qtm-reply 1 0))    ; SetBarrierPosition
    (#x07 (qtm-reply 2 0) (out 2 *qtm-initialized*))          ; IsInitialized
    (#x08 (qtm-reply 2 0) (out 2 *qtm-barrier-pos*))          ; GetBarrierPosition
    (t (ipc-unknown (iface-of "xspe::ctr::qtm") *ipc-cmd*)))
  nil)

(defun ipc-qtm () (qtm-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x02 #x03 #x04 #x05 #x06 #x07 #x08))
    (ctr-body-add "xspe::ctr::qtm" c 'ipc-qtm)))
