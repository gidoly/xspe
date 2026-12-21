;;;; xcd.lisp - Horizon xcd IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Stateful data format, MCU state, and NFC discovery tracking for xcd.

(in-package :os.horizon.service)

(declaim (type (unsigned-byte 32) *xcd-fmt* *xcd-mcu-state* *xcd-nfc-disc*))
(defparameter *xcd-fmt* 0)
(defparameter *xcd-mcu-state* 0)
(defparameter *xcd-nfc-disc* 0)

(defun xcd-reset ()
  "reset xcd HLE state at boot (services-reset, hooks.lisp)"
  (setq *xcd-fmt* 0 *xcd-mcu-state* 0 *xcd-nfc-disc* 0)
  nil)

(defipc-command "nn::xcd::detail::ISystemServer" 0 "GetDataFormat"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *xcd-fmt*) rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 1 "SetDataFormat"
  :args ((in-raw (bytes #x4 4)))
  (setq *xcd-fmt* (wr32 in-raw)) rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 2 "GetMcuState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *xcd-mcu-state*) rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 3 "SetMcuState"
  :args ((in-raw (bytes #x4 4)))
  (setq *xcd-mcu-state* (wr32 in-raw)) rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 4 "GetMcuVersionForNfc"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 5 "CheckNfcDevicePower"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 6 "SetMcuStateImmediate"
  :args ((in-raw (bytes #x4 4)))
  (setq *xcd-mcu-state* (wr32 in-raw)) rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 10 "SetNfcEvent"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 11 "GetNfcInfo"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 12 "StartNfcDiscovery"
  (setq *xcd-nfc-disc* 1) rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 13 "StopNfcDiscovery"
  (setq *xcd-nfc-disc* 0) rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 14 "StartNtagRead"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 15 "StartNtagWrite"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 16 "SendNfcRawData"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 17 "RegisterMifareKey"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 18 "ClearMifareKey"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 19 "StartMifareRead"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 20 "StartMifareWrite"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 101 "GetAwakeTriggerReasonForLeftRail"
  :outs ((out-raw (bytes #x8 8)))
  (sysg-zero-out out-raw 8)
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 102 "GetAwakeTriggerReasonForRightRail"
  :outs ((out-raw (bytes #x8 8)))
  (sysg-zero-out out-raw 8)
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 103 "GetAwakeTriggerBatteryLevelTransitionForLeftRail"
  :outs ((out-raw (bytes #x3 1)))
  (sysg-zero-out out-raw 3)
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 104 "GetAwakeTriggerBatteryLevelTransitionForRightRail"
  :outs ((out-raw (bytes #x3 1)))
  (sysg-zero-out out-raw 3)
  rc-ok)
