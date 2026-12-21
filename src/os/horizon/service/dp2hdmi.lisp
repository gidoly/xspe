;;;; dp2hdmi.lisp - Horizon dp2hdmi IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Stateful firmware update state and reset tracking for dp2hdmi.

(in-package :os.horizon.service)

(declaim (type (unsigned-byte 32) *dp2hdmi-upd-state*))
(defparameter *dp2hdmi-upd-state* 0)

(defun dp2hdmi-reset ()
  "reset dp2hdmi HLE firmware update state at boot (services-reset, hooks.lisp)"
  (setq *dp2hdmi-upd-state* 0)
  nil)

(defipc-command "nn::dp2hdmi::detail::IDp2hdmiController" 0 "GetFirmwareVersion"
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 4 1) (out-put (+ out-raw 4) 4 0) (out-put (+ out-raw 8) 8 0) rc-ok)

(defipc-command "nn::dp2hdmi::detail::IDp2hdmiController" 1 "GetAvailableFirmwareVersion"
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 4 1) (out-put (+ out-raw 4) 4 0) (out-put (+ out-raw 8) 8 0) rc-ok)

(defipc-command "nn::dp2hdmi::detail::IDp2hdmiController" 2 "CheckFirmwareUpdateRequired"
  :outs ((out-raw (bytes #x4 4)))
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::dp2hdmi::detail::IDp2hdmiController" 3 "StartFirmwareUpdate"
  (setq *dp2hdmi-upd-state* 1)
  rc-ok)

(defipc-command "nn::dp2hdmi::detail::IDp2hdmiController" 4 "StartFirmwareUpdateWithSpecifiedImage"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  (setq *dp2hdmi-upd-state* 1)
  rc-ok)

(defipc-command "nn::dp2hdmi::detail::IDp2hdmiController" 5 "GetFirmwareUpdateState"
  :outs ((out-raw (bytes #x10 8)))
  (sysg-zero-out out-raw 16)
  (out-put out-raw 4 *dp2hdmi-upd-state*)
  rc-ok)

(defipc-command "nn::dp2hdmi::detail::IDp2hdmiController" 6 "ResetDevice"
  (setq *dp2hdmi-upd-state* 0)
  rc-ok)

(defipc-command "nn::dp2hdmi::detail::IDp2hdmiController" 7 "StartBootFirmwareUpdate"
  rc-ok)

(defipc-command "nn::dp2hdmi::detail::IDp2hdmiController" 8 "StartBootFirmwareUpdateWithSpecifiedImage"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::dp2hdmi::detail::IDp2hdmiController" 9 "GetBootFirmwareVersion"
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 4 1) (out-put (+ out-raw 4) 4 0) (out-put (+ out-raw 8) 8 0) rc-ok)
