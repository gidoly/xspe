;;;; omm.lisp - the IPC declarations of omm's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :os.horizon.service)

(defipc-interface "nn::omm::detail::ICradleFirmwareUpdater" :fallback "stub_ok")
(defipc-interface "nn::omm::detail::IOperationModeManager" :fallback "stub_ok")
(defipc-interface "nn::omm::srv::IDisplayLayerControl" :fallback "stub_ok")

(defipc-command "nn::omm::srv::IDisplayLayerControl" 600 "Cmd600"
  :unserved t :nosig t :firmware "14.0.0-16.1.0")
