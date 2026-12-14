;;;; pctl.lisp - the IPC declarations of pctl's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :os.horizon.service)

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
