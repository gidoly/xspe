;;;; srepo.lisp - the IPC declarations of srepo's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :os.horizon.service)

(defipc-interface "nn::srepo::detail::ipc::IAsyncContext" :fallback "stub_ok")
(defipc-interface "nn::srepo::detail::ipc::ISrepoService" :fallback "stub_ok")
(defipc-interface "nn::srepo::detail::ipc::ISyslogLogger" :fallback "stub_ok")

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11003 "NotifyUserClosed"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11004 "NotifyUserOpened"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 13001 "SaveSyslogReport"
  :unserved t :nosig t :firmware "0.0.0+")
