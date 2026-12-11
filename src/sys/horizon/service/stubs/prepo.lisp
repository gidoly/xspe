;;;; prepo.lisp - the IPC declarations of prepo's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 10501 "SendReport"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::prepo::detail::ipc::IAsyncContext"))
  :unserved t :unsorted t :firmware "22.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 30300 "GetStorageUsage"
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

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
