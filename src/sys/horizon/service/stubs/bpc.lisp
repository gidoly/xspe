;;;; bpc.lisp - the IPC declarations of bpc's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::bpc::IBoardPowerControlManager" :services ("bpc:c") :fallback "stub_ok")
(defipc-interface "nn::bpc::IPowerButtonManager" :services ("bpc:b") :fallback "stub_ok")
(defipc-interface "nn::bpc::IRtcManager" :services ("bpc:r") :fallback "stub_ok")
(defipc-interface "nn::bpc::IWakeupConfigManager" :services ("bpc:w") :fallback "stub_ok")

(defipc-command "nn::bpc::IBoardPowerControlManager" 4 "GetAcOk"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "GetAcOk 0.0.0+; GetAcOk 0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::bpc::IBoardPowerControlManager" 6 "GetSleepButtonState"
  :unserved t :nosig t :firmware "2.0.0-13.2.1")

(defipc-command "nn::bpc::IBoardPowerControlManager" 8 "CreateWakeupTimer"
  :unserved t :nosig t :firmware "2.0.0-9.2.0")

(defipc-command "nn::bpc::IBoardPowerControlManager" 9 "CancelWakeupTimer"
  :unserved t :nosig t :firmware "2.0.0-9.2.0")

(defipc-command "nn::bpc::IBoardPowerControlManager" 10 "EnableWakeupTimerOnDevice"
  :unserved t :nosig t :firmware "2.0.0-9.2.0")

(defipc-command "nn::bpc::IBoardPowerControlManager" 11 "CreateWakeupTimerEx"
  :unserved t :nosig t :firmware "3.0.0-9.2.0")

(defipc-command "nn::bpc::IBoardPowerControlManager" 12 "GetLastEnabledWakeupTimerType"
  :unserved t :nosig t :firmware "3.0.0-9.2.0")

(defipc-command "nn::bpc::IBoardPowerControlManager" 13 "CleanAllWakeupTimers"
  :unserved t :nosig t :firmware "3.0.0-9.2.0")

(defipc-command "nn::bpc::IPowerButtonManager" 0 "GetSleepButtonState"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::bpc::IPowerButtonManager" 1 "GetPowerButtonEvent"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::bpc::IRtcManager" 0 "GetRtcTime"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::bpc::IRtcManager" 1 "SetRtcTime"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::bpc::IRtcManager" 2 "GetRtcResetDetected"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::bpc::IRtcManager" 3 "ClearRtcResetDetected"
  :unserved t :nosig t :firmware "2.0.0+")

(defipc-command "nn::bpc::IRtcManager" 4 "SetUpRtcResetOnShutdown"
  :unserved t :nosig t :firmware "3.0.0+")

(defipc-command "nn::bpc::IWakeupConfigManager" 0 "CreateWakeupTimer"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::bpc::IWakeupConfigManager" 1 "CancelWakeupTimer"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::bpc::IWakeupConfigManager" 2 "EnableWakeupTimerOnDevice"
  :unserved t :nosig t :firmware "0.0.0+")
