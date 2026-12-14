;;;; prepo.lisp - the IPC declarations of prepo's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :os.horizon.service)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 90101 "Cmd90101"
  :unserved t :nosig t :firmware "1.0.0+")

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 90102 "Cmd90102"
  :unserved t :nosig t :firmware "1.0.0+")

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 90200 "GetStatistics_90200"
  :unserved t :nosig t :firmware "5.0.0-5.1.0")

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 90201 "GetThroughputHistory_90201"
  :unserved t :nosig t :firmware "5.0.0-5.1.0")

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 90300 "GetLastUploadError_90300"
  :unserved t :nosig t :firmware "5.0.0-5.1.0")
