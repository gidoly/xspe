;;;; apm.lisp - the IPC declarations of apm's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::apm::IManagerPrivileged" :fallback "stub_ok")
(defipc-interface "nn::apm::ISystemManager" :services ("apm:sys") :fallback "stub_ok")

(defipc-command "nn::apm::IManager" 2 "GetThrottlingState"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::apm::IManager" 3 "GetLastThrottlingState"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::apm::IManager" 4 "ClearLastThrottlingState"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::apm::IManager" 5 "LoadAndApplySettings"
  :unserved t :nosig t :firmware "5.0.0+")

(defipc-command "nn::apm::IManager" 7 "GetCurrentPerformanceConfiguration"
  :unserved t :nosig t :firmware "7.0.0+")

(defipc-command "nn::apm::IManagerPrivileged" 0 "OpenSession"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::apm::ISystemManager" 0 "RequestPerformanceMode"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::apm::ISystemManager" 1 "GetPerformanceEvent"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::apm::ISystemManager" 2 "GetThrottlingState"
  :outs ((out-raw (bytes #x28 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::apm::ISystemManager" 3 "GetLastThrottlingState"
  :outs ((out-raw (bytes #x28 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::apm::ISystemManager" 4 "ClearLastThrottlingState"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::apm::ISystemManager" 5 "LoadAndApplySettings"
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::apm::ISystemManager" 6 "SetCpuBoostMode"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::apm::ISystemManager" 7 "GetCurrentPerformanceConfiguration"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::apm::ISystemManager" 8 "GetCurrentPerformanceMode"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "17.0.0+" :layout "ns1/23.0.1")
