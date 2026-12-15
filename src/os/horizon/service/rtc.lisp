;;;; rtc.lisp - Horizon rtc IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for rtc promoted from service/stubs.

(in-package :os.horizon.service)

;;;; UNVERIFIED: HLE state and IPC handlers for rtc (time offset + reset detected state) without retail Switch 1 HW validation.
(declaim
  (type (unsigned-byte 64) *sg-rtc-last* *sg-rtc-offset*)
  (type (unsigned-byte 8) *sg-rtc-alarm* *sg-rtc-reset-det* *sg-rtc-reset-on-shutdown*)
)

(defparameter *sg-rtc-alarm* 0)
(defparameter *sg-rtc-last* 0)
(defparameter *sg-rtc-offset* 0)
(defparameter *sg-rtc-reset-det* 0)
(defparameter *sg-rtc-reset-on-shutdown* 0)

(defun rtc-reset ()
  "reset rtc batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *sg-rtc-alarm* 0 *sg-rtc-last* 0 *sg-rtc-offset* 0
        *sg-rtc-reset-det* 0 *sg-rtc-reset-on-shutdown* 0)
  nil)

(defipc-command "nn::rtc::IRtcManager" 1 "SetTimeInSeconds"
  :args ((in-raw (bytes #x10 8)))
  (let ((tsec (wr64 (+ in-raw 8))))
    (declare (type (unsigned-byte 64) tsec))
    (setq *sg-rtc-last* tsec
          *sg-rtc-offset* (wrap 64 (- tsec (time-wall-seconds)))))
  rc-ok)

(defipc-command "nn::rtc::IRtcManager" 2 "SetResetOnShutdown"
  :args ((in-raw (bytes #x8 8)))
  (setq *sg-rtc-reset-on-shutdown* (if (/= (wr8 (+ in-raw 4)) 0) 1 0)) rc-ok)

(defipc-command "nn::rtc::IRtcManager" 4 "ClearResetDetected"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-rtc-reset-det* 0) rc-ok)

(defipc-command "nn::rtc::IRtcManager" 10 "EnableAlarm"
  :args ((in-raw (bytes #x10 8)))
  (setq *sg-rtc-alarm* 1) rc-ok)

(defipc-command "nn::rtc::IRtcManager" 11 "DisableRtcAlarm"
  :args ((in-raw (bytes #x8 8)))
  (setq *sg-rtc-alarm* 0) rc-ok)

(defipc-command "nn::rtc::IRtcManager" 12 "Cmd12"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::rtc::IRtcManager" 13 "Cmd13"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x2 2)))
  (out-put out-raw 2 (logand *sg-rtc-alarm* #xFFFF)) rc-ok)

(defipc-command "nn::rtc::IRtcManager" 14 "Cmd14"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size)
  (sysg-zero-out out-raw 8)
  rc-ok)

(defipc-command "nn::rtc::IRtcManager" 15 "Cmd15"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::rtc::IRtcManager" 0 "GetTimeInSeconds"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 (wrap 64 (+ (time-wall-seconds) *sg-rtc-offset*)))
  rc-ok)

(defipc-command "nn::rtc::IRtcManager" 3 "GetResetDetected"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sg-rtc-reset-det*)
  rc-ok)
