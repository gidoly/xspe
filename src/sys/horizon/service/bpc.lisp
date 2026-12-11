;;;; bpc.lisp - Horizon bpc IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for bpc promoted from service/stubs.

(in-package :sys.horizon.service)

(declaim
  (type (unsigned-byte 8) *si-bpc-rtc-reset*)
)

(defparameter *si-bpc-rtc-reset* 0)

(defun bpc-reset ()
  "reset bpc batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *si-bpc-rtc-reset* 0)
  nil)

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
  (sysmisc-event out-handle0 0))

(defipc-command "nn::bpc::IBoardPowerControlManager" 7 "GetPowerButtonEvent"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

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
