;;;; am.lisp - the IPC declarations of am's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :os.horizon.service)

(defipc-interface "nn::am::service::IApmManager" :fallback "stub_ok")
(defipc-interface "nn::am::service::IApmSession" :fallback "stub_ok")
(defipc-interface "nn::am::service::IAppletAccessor" :fallback "stub_ok")
(defipc-interface "nn::am::service::IAppletAlternativeFunctions" :fallback "stub_ok")
(defipc-interface "nn::am::service::IAppletCommonFunctions" :fallback "stub_ok")
(defipc-interface "nn::am::service::IApplicationAccessor" :fallback "stub_ok")
(defipc-interface "nn::am::service::IApplicationCreator" :fallback "stub_ok")
(defipc-interface "nn::am::service::IApplicationObserver" :fallback "stub_ok")
(defipc-interface "nn::am::service::ICradleFirmwareUpdater" :fallback "stub_ok")
(defipc-interface "nn::am::service::IGlobalStateController" :fallback "stub_ok")
(defipc-interface "nn::am::service::IGpuErrorHandler" :fallback "stub_ok")
(defipc-interface "nn::am::service::IHomeMenuFunctions" :fallback "stub_ok")
(defipc-interface "nn::am::service::ILibraryAppletProxy" :fallback "stub_ok")
(defipc-interface "nn::am::service::ILibraryAppletSelfAccessor" :fallback "stub_ok")
(defipc-interface "nn::am::service::IMovieWriter" :fallback "stub_ok")
(defipc-interface "nn::am::service::INotificationReceiver" :fallback "stub_ok")
(defipc-interface "nn::am::service::INotificationSender" :fallback "stub_ok")
(defipc-interface "nn::am::service::INxCompatApplicationFunctions" :fallback "stub_ok")
(defipc-interface "nn::am::service::IOverlayAppletProxy" :fallback "stub_ok")
(defipc-interface "nn::am::service::IOverlayFunctions" :fallback "stub_ok")
(defipc-interface "nn::am::service::ISenderService" :fallback "stub_ok")
(defipc-interface "nn::am::service::IStorageChannel" :fallback "stub_ok")
(defipc-interface "nn::am::service::ISystemAppletControllerForDebug" :fallback "stub_ok")
(defipc-interface "nn::am::service::ISystemAppletProxy" :fallback "stub_ok")
(defipc-interface "nn::am::service::ISystemProcessCommonFunctions" :fallback "stub_ok")

(defipc-command "nn::am::service::IDebugFunctions" 1 "OpenMainApplication"
  :unserved t :nosig t :firmware "1.0.0-9.2.0")

(defipc-command "nn::am::service::IDebugFunctions" 403 "Cmd403"
  :args ((in-raw (bytes #xC 4)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 2000 "Cmd2000"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 10000 "Cmd10000"
  :args ((in-raw (bytes #xC 4)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::am::service::ISystemProcessCommonFunctions" 0 "Cmd0"
  :unserved t :nosig t :firmware "Cmd0 0.0.0+; Cmd0 19.0.0+")
