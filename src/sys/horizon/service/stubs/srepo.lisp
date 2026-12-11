;;;; srepo.lisp - the IPC declarations of srepo's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::srepo::detail::ipc::IAsyncContext" :fallback "stub_ok")
(defipc-interface "nn::srepo::detail::ipc::ISrepoService" :fallback "stub_ok")
(defipc-interface "nn::srepo::detail::ipc::ISyslogLogger" :fallback "stub_ok")

(defipc-command "nn::srepo::detail::ipc::IAsyncContext" 0 "GetSystemEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::srepo::detail::ipc::IAsyncContext" 1 "Cancel"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::srepo::detail::ipc::IAsyncContext" 2 "GetResult"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 10100 "SaveReport"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9) (buf1 #x5))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 10101 "SaveReportWithUser"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x9) (buf1 #x5))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 10300 "SendReportWithUser"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x9))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::srepo::detail::ipc::IAsyncContext"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11003 "NotifyUserClosed"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11004 "NotifyUserOpened"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 12000 "RegisterWatchdog"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 12001 "UnregisterWatchdog"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 13001 "SaveSyslogReport"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 20200 "GetPushEventReadableHandle"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")
