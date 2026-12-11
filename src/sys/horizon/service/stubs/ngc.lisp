;;;; ngc.lisp - the IPC declarations of ngc's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::ngc::t::detail::INotifier" :fallback "stub_ok") ; nxOnly
(defipc-interface "nn::ngc::t::detail::IService" :fallback "stub_ok") ; nxOnly
(defipc-interface "nn::ngc::t::detail::IServiceWithManagementApi" :services ("ngct:s") :fallback "stub_ok") ; nxOnly

(defipc-command "nn::ngc::t::detail::INotifier" 0 "GetSystemEvent"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::ngc::t::detail::IServiceWithManagementApi" 0 "Match"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::ngc::t::detail::IServiceWithManagementApi" 1 "Filter"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::ngc::t::detail::IServiceWithManagementApi" 100 "ConfigureAutoUpdateSetting"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::ngc::t::detail::IServiceWithManagementApi" 101 "RequestResourceUpdateCheck"
  :unserved t :nosig t :firmware "9.1.0+")

(defipc-command "nn::ngc::t::detail::IServiceWithManagementApi" 110 "Reload"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::ngc::t::detail::IServiceWithManagementApi" 111 "IsReloadRequired"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::ngc::t::detail::IServiceWithManagementApi" 112 "TryAcquireReloadRequestNotifier"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::ngc::t::detail::IServiceWithManagementApi" 120 "CalculateContentFingerprint"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::ngc::t::detail::IServiceWithManagementApi" 130 "TryEnableTemporalPassThrough"
  :unserved t :nosig t :firmware "10.0.0+")
