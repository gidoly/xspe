;;;; bpc.lisp - Horizon bpc IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for bpc promoted from service/stubs.

(in-package :os.horizon.service)

(declaim
  (type (unsigned-byte 8) *si-bpc-rtc-reset* *si-bpc-rtc-on-shutdown*)
  (type (unsigned-byte 64) *si-bpc-rtc-time*)
  (type (unsigned-byte 32) *bpc-power-ev* *bpc-pwrbtn-ev* *bpc-pb-btn-ev*)
)

(defparameter *si-bpc-rtc-reset* 0)
(defparameter *si-bpc-rtc-on-shutdown* 0)
(defparameter *si-bpc-rtc-time* 0)
(defparameter *bpc-power-ev* event-max)
(defparameter *bpc-pwrbtn-ev* event-max)
(defparameter *bpc-pb-btn-ev* event-max)

(defun bpc-reset ()
  "reset bpc batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *si-bpc-rtc-reset* 0 *si-bpc-rtc-on-shutdown* 0 *si-bpc-rtc-time* 0
        *bpc-power-ev* event-max *bpc-pwrbtn-ev* event-max *bpc-pb-btn-ev* event-max)
  nil)

(defmacro bpc-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

(defipc-command "nn::bpc::IBoardPowerControlManager" 0 "ShutdownSystem"
  rc-ok)

(defipc-command "nn::bpc::IBoardPowerControlManager" 1 "RebootSystem"
  rc-ok)

(defipc-command "nn::bpc::IBoardPowerControlManager" 2 "GetWakeupReason"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bpc::IBoardPowerControlManager" 3 "GetShutdownReason"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bpc::IBoardPowerControlManager" 5 "GetPowerEvent"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (bpc-give-event *bpc-power-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::bpc::IBoardPowerControlManager" 7 "GetPowerButtonEvent"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (bpc-give-event *bpc-pwrbtn-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::bpc::IBoardPowerControlManager" 14 "GetPowerButton"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::bpc::IBoardPowerControlManager" 15 "SetUpRtcResetOnShutdown"
  (setq *si-bpc-rtc-reset* 1) rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::bpc::IBoardPowerControlManager" 4 "GetAcOk"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1)
  rc-ok)

;; UNVERIFIED: bpc:b and bpc:r commands promoted from stubs/bpc.lisp
(defipc-interface "nn::bpc::IPowerButtonManager" :prefix "bpcpwr" :services ("bpc:b") :fallback "stub_ok")
(defipc-interface "nn::bpc::IRtcManager" :prefix "bpcrtc" :services ("bpc:r") :fallback "stub_ok")

(defipc-command "nn::bpc::IPowerButtonManager" 0 "GetSleepButtonState"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1)
  rc-ok)

(defipc-command "nn::bpc::IPowerButtonManager" 1 "GetPowerButtonEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (bpc-give-event *bpc-pb-btn-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::bpc::IRtcManager" 0 "GetRtcTime"
  :outs ((time u64))
  (setq time (if (/= *si-bpc-rtc-time* 0) *si-bpc-rtc-time* (time-wall-seconds)))
  rc-ok)

(defipc-command "nn::bpc::IRtcManager" 1 "SetRtcTime"
  :args ((time u64))
  (setq *si-bpc-rtc-time* time)
  rc-ok)

(defipc-command "nn::bpc::IRtcManager" 2 "GetRtcResetDetected"
  :outs ((detected b8))
  (setq detected *si-bpc-rtc-reset*)
  rc-ok)

(defipc-command "nn::bpc::IRtcManager" 3 "ClearRtcResetDetected"
  (setq *si-bpc-rtc-reset* 0)
  rc-ok)

(defipc-command "nn::bpc::IRtcManager" 4 "SetUpRtcResetOnShutdown"
  :args ((enabled b8))
  (setq *si-bpc-rtc-on-shutdown* (if (/= enabled 0) 1 0))
  rc-ok)
