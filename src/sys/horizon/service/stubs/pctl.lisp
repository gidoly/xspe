;;;; pctl.lisp - the IPC declarations of pctl's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1003 "ConfirmResumeApplicationPermission"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1006 "IsRestrictionTemporaryUnlocked"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1010 "IsRestrictedSystemSettingsEntered"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1012 "GetRestrictedFeatures"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1013 "ConfirmStereoVisionPermission"
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1014 "ConfirmPlayableApplicationVideoOld"
  :buffers ((buf0 #x9))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1015 "ConfirmPlayableApplicationVideo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x9))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1016 "ConfirmShowNewsPermission"
  :buffers ((buf0 #x9))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1017 "EndFreeCommunication"
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1019 "ConfirmLaunchApplicationPermission_1019"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1033 "SetSafetyLevel"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1035 "GetCurrentSettings"
  :outs ((out-raw (bytes #x3 1)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1425 "RequestPostEvents"
  :unserved t :nosig t :firmware "6.0.0-19.0.1")

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1426 "GetPostEventInterval"
  :unserved t :nosig t :firmware "11.0.0-19.0.1")

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1427 "SetPostEventInterval"
  :unserved t :nosig t :firmware "11.0.0-19.0.1")

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1456 "GetPlayTimerSettingsOld"
  :unserved t :nosig t :firmware "GetPlayTimerSettings 1.0.0-17.0.1; GetPlayTimerSettingsOld 18.0.0-20.5.0")

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1951 "SetPlayTimerSettingsForDebugOld"
  :unserved t :nosig t :firmware "SetPlayTimerSettingsForDebug 1.0.0-17.0.1; SetPlayTimerSettingsForDebugOld 18.0.0-20.5.0")
