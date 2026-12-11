;;;; dp2hdmi.lisp - Horizon dp2hdmi IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for dp2hdmi promoted from service/stubs.

(in-package :sys.horizon.service)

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
  rc-ok)

(defipc-command "nn::dp2hdmi::detail::IDp2hdmiController" 4 "StartFirmwareUpdateWithSpecifiedImage"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::dp2hdmi::detail::IDp2hdmiController" 5 "GetFirmwareUpdateState"
  :outs ((out-raw (bytes #x10 8)))
  (sysg-zero-out out-raw 16)
  rc-ok)

(defipc-command "nn::dp2hdmi::detail::IDp2hdmiController" 6 "ResetDevice"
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
