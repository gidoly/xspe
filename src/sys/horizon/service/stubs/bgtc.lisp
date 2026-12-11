;;;; bgtc.lisp - the IPC declarations of bgtc's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::bgtc::IStateControlService" :services ("bgtc:sc") :fallback "stub_ok")
(defipc-interface "nn::bgtc::ITaskService" :services ("bgtc:t") :fallback "stub_ok")

(defipc-command "nn::bgtc::IStateControlService" 1 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::bgtc::IStateControlService" 2 "GetStateChangedEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::bgtc::ITaskService" 3 "GetTriggerEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::bgtc::ITaskService" 14 "GetScheduleEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::bgtc::ITaskService" 100 "CreateTaskService"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::bgtc::ITaskService" 101 "GetOperationMode"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")
