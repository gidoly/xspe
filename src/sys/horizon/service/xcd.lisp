;;;; xcd.lisp - Horizon xcd IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for xcd promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::xcd::detail::ISystemServer" 0 "GetDataFormat"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 1 "SetDataFormat"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 2 "GetMcuState"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 3 "SetMcuState"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 4 "GetMcuVersionForNfc"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 5 "CheckNfcDevicePower"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 6 "SetMcuStateImmediate"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 10 "SetNfcEvent"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 11 "GetNfcInfo"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 12 "StartNfcDiscovery"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 13 "StopNfcDiscovery"
  rc-ok)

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
