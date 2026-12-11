;;;; omm.lisp - the IPC declarations of omm's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::omm::detail::ICradleFirmwareUpdater" :fallback "stub_ok")
(defipc-interface "nn::omm::detail::IOperationModeManager" :fallback "stub_ok")
(defipc-interface "nn::omm::srv::IDisplayLayerControl" :fallback "stub_ok")

(defipc-command "nn::omm::detail::IOperationModeManager" 0 "GetOperationMode"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "GetOperationMode 0.0.0+; GetOperationMode 0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::omm::detail::IOperationModeManager" 1 "GetOperationModeChangeEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "GetOperationModeChangeEvent 0.0.0+; GetOperationModeChangeEvent 0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::omm::detail::IOperationModeManager" 5 "GetCradleStatus"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "GetCradleStatus 0.0.0+; GetCradleStatus 0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::omm::detail::IOperationModeManager" 11 "GetDefaultDisplayResolution"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "GetDefaultDisplayResolution 3.0.0+; GetDefaultDisplayResolution 3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::omm::srv::IDisplayLayerControl" 600 "Cmd600"
  :unserved t :nosig t :firmware "14.0.0-16.1.0")
