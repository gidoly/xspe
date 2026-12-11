;;;; usb.lisp - the IPC declarations of usb's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::usb::ds::IDsEndpoint" :fallback "stub_ok")
(defipc-interface "nn::usb::ds::IDsInterface" :fallback "stub_ok")
(defipc-interface "nn::usb::ds::IDsRootSession" :fallback "stub_ok")
(defipc-interface "nn::usb::ds::IDsService" :fallback "stub_ok")
(defipc-interface "nn::usb::hs::IClientEpSession" :fallback "stub_ok")
(defipc-interface "nn::usb::hs::IClientIfSession" :fallback "stub_ok")
(defipc-interface "nn::usb::hs::IClientRootSession" :services ("usb:hs") :fallback "stub_ok")
(defipc-interface "nn::usb::pd::detail::IPdCradleManager" :services ("usb:pd:c") :fallback "stub_ok")
(defipc-interface "nn::usb::pd::detail::IPdCradleSession" :fallback "stub_ok")
(defipc-interface "nn::usb::pd::detail::IPdManager" :services ("usb:pd") :fallback "stub_ok")
(defipc-interface "nn::usb::pd::detail::IPdManufactureManager" :services ("usb:pd:m") :fallback "stub_ok")
(defipc-interface "nn::usb::pd::detail::IPdManufactureSession" :fallback "stub_ok")
(defipc-interface "nn::usb::pd::detail::IPdSession" :fallback "stub_ok")
(defipc-interface "nn::usb::pm::IPmMainService" :fallback "stub_ok")
(defipc-interface "nn::usb::pm::IPmObserverService" :services ("usb:obsv") :fallback "stub_ok")
(defipc-interface "nn::usb::pm::IPmService" :services ("usb:pm") :fallback "stub_ok")
(defipc-interface "nn::usb::qdb::IQdbManager" :services ("usb:qdb") :fallback "stub_ok")

(defipc-command "nn::usb::ds::IDsEndpoint" 8 "Cmd8"
  :unserved t :nosig t :firmware "11.0.0-14.1.2")

(defipc-command "nn::usb::ds::IDsEndpoint" 9 "Cmd9"
  :unserved t :nosig t :firmware "11.0.0-14.1.2")

(defipc-command "nn::usb::ds::IDsService" 12 "GetSpeed_12"
  :unserved t :nosig t :firmware "8.0.0-10.2.0")

(defipc-command "nn::usb::pd::detail::IPdManufactureManager" 0 "OpenManufactureSession"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::usb::pd::detail::IPdManufactureSession" 0 "GetHostPdcFirmwareType"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::usb::pd::detail::IPdManufactureSession" 1 "GetHostPdcFirmwareRevision"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::usb::pd::detail::IPdManufactureSession" 2 "GetHostPdcManufactureId"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::usb::pd::detail::IPdManufactureSession" 3 "GetHostPdcDeviceId"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::usb::pm::IPmService" 0 "GetPowerEvent"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::usb::pm::IPmService" 1 "GetPowerState"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::usb::pm::IPmService" 2 "GetDataEvent"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::usb::pm::IPmService" 3 "GetDataRole"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::usb::pm::IPmService" 4 "SetDiagData"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::usb::pm::IPmService" 5 "GetDiagData"
  :unserved t :nosig t :firmware "0.0.0+")
